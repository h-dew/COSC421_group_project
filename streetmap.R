library(tidyverse)
library(osmdata)
library(osmextract)
library(igraph)
library(sf)


# GLOBAL STATICS
crs = 3005 # BC gov coordinate system. took some finding to figure this one out
crash_network_path = "dataset/clean/crashes_kel_kam.csv"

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
    force_vectortranslate = FALSE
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
	
  # cut each road at its nodes: one segment per stretch between nodes
  by_way   <- split(seq_along(key), way)
  seg_list <- lapply(by_way, function(ix) {
    n <- which(is_node[ix])
    Map(function(a, b) ix[a:b], head(n, -1), tail(n, -1))
  })
  seg_way <- rep(as.integer(names(by_way)), lengths(seg_list))
  seg_idx <- unlist(seg_list, recursive = FALSE)

  len  <- vapply(seg_idx, function(i) sum(sqrt(diff(X[i])^2 + diff(Y[i])^2)), numeric(1))
  from <- node_id[vapply(seg_idx, function(i) i[1], integer(1))]
  to   <- node_id[vapply(seg_idx, function(i) i[length(i)], integer(1))]

  # drop zero-length pieces, keep only the largest connected component
  keep <- len > 0
  seg_idx <- seg_idx[keep]; seg_way <- seg_way[keep]
  len <- len[keep]; from <- from[keep]; to <- to[keep]

  comp <- components(edge_graph(from, to, nrow(node_xy)))
  keep <- comp$membership[from] == which.max(comp$csize)
  seg_idx <- seg_idx[keep]; seg_way <- seg_way[keep]
  len <- len[keep]; from <- from[keep]; to <- to[keep]

  used    <- sort(unique(c(from, to)))               # renumber nodes 1..n
  from    <- match(from, used)
  to      <- match(to, used)
  node_xy <- node_xy[used, , drop = FALSE]

  # assemble outputs
  attrs <- st_drop_geometry(roads)[seg_way, , drop = FALSE]
  rownames(attrs) <- NULL
  attrs$from   <- from
  attrs$to     <- to
  attrs$weight <- len                                 # metres
  geom  <- st_sfc(lapply(seg_idx, function(i) st_linestring(cbind(X[i], Y[i]))), crs = crs)
  edges <- st_sf(attrs, geometry = geom)

  nodes <- st_as_sf(
    data.frame(id = seq_len(nrow(node_xy)), X = node_xy[, 1], Y = node_xy[, 2]),
    coords = c("X", "Y"), crs = crs
  )

  g <- edge_graph(from, to, nrow(node_xy))
  E(g)$weight  <- len
  E(g)$highway <- edges$highway

  list(g = g, edges = edges, nodes = nodes)}

# THIS FUNCTION RECEIVED GENEROUS HELP FROM DEEPSEEK (flash V4.1)
# we need it for matching names of roads (and intersections between them by extension)
dirs <- "n|s|e|w|ne|nw|se|sw|north|south|east|west"
clean_name <- function(x) {
  x %>%
    str_to_lower() %>%
    str_remove_all("\\S*[^\\x{00}-\\x{7F}]\\S*") %>%   # needed for matching univ way, osm name includes it in Syilx
    str_remove("^near ") %>%
    str_remove_all("[.']") %>%                    # K.L.O. -> klo, O'Reilly -> oreilly
    str_replace_all("[[:punct:]]", " ") %>%
    str_replace_all("\\bsaint\\b", "st") %>%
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

# NAME LOOKUP: OSM street names plus highway numbers from the ref tag 
edges_df <- edges_sf %>% st_drop_geometry() %>% mutate(row = row_number())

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


# CRASHES
crashes <- read_csv(crash_network_path) %>%
  filter(city == network_city_name, !is.na(street)) %>%
  mutate(w            = n_crashes,                 # each row can hold several crashes
	 street_clean = clean_name(street), 
         cross_clean  = clean_name(cross_street))

# intersection rows
# find the node/nodes where the two named streets meet
hit_nodes <- map2(crashes$street_clean, crashes$cross_clean, function(s, x) {
  if (is.na(x) || x == "") return(integer(0))
  base::intersect(nodes_by_name[[s]], nodes_by_name[[x]])
})
at_node <- lengths(hit_nodes) > 0

node_hits <- crashes[at_node, ] %>%
  mutate(nodes = hit_nodes[at_node], w = w / lengths(nodes)) %>%   # split if several nodes match
  unnest_longer(nodes, values_to = "node") %>%
  group_by(node) %>%
  summarise(n = sum(w), .groups = "drop")

node_crashes <- numeric(nrow(nodes_sf))
node_crashes[node_hits$node] <- node_hits$n

# try to match remaining spread across the street's segments in proportion to length
street_rows <- crashes[!at_node, ]

seg <- lookup %>%
  mutate(key = edges_sf$key[row], len = edges_sf$weight[row]) %>%
  distinct(nm, key, .keep_all = TRUE)
street_tot <- seg %>% group_by(nm) %>% summarise(total_len = sum(len), .groups = "drop")

alloc <- street_rows %>%
  group_by(nm = street_clean) %>%
  summarise(w = sum(w), .groups = "drop") %>%
  inner_join(seg, by = "nm") %>%
  inner_join(street_tot, by = "nm") %>%
  mutate(n = w * len / total_len) %>%
  group_by(key) %>%
  summarise(n = sum(n), .groups = "drop")

# cleanup nas
edges_sf$n_crashes <- replace_na(alloc$n[match(edges_sf$key, alloc$key)], 0)

# holy moly i think we did it, print info
total_w <- sum(crashes$w)
cat("Crashes placed at intersections:", round(100 * sum(crashes$w[at_node]) / total_w, 1), "%\n")
unmatched <- street_rows %>% filter(!street_clean %in% lookup$nm)
cat("Crashes with no matching street name:", round(100 * sum(unmatched$w) / total_w, 1), "%\n")
unmatched %>% count(street, wt = w, sort = TRUE) %>% head(15)   # fix the worst offenders in clean_name()

# these roads fall outside city boundary, so they can safely be ignored


# RISK CALCULATION

# calculation values
beta        <- 100    # metres of extra "distance" for the worst intersections

# calculate a crash risk per road type based on ICBC data
# each OSM roadway type gets its own crashes/km value
class_rates <- edges_sf %>%
  st_drop_geometry() %>%
  group_by(highway) %>%
  summarise(km = sum(weight) / 1000,
            crashes = sum(n_crashes),
            crashes_per_km = crashes / km)

# crashes per km by road type
class_rates %>%
  arrange(desc(crashes_per_km)) %>%
  mutate(km = round(km, 1),
         crashes = round(crashes, 1),
         crashes_per_km = round(crashes_per_km, 2)) %>%
  print(n = Inf)

# obviously, larger roads have more crashes per km. by quite a significant amount.



# calculate expected crashes for each edge based on roadway type and length
edges_sf$expected <- class_rates$crashes_per_km[match(edges_sf$highway, class_rates$highway)] *
  (edges_sf$weight / 1000)

# BAR GRAPH!! crashes per km by road type
dir.create("figures", showWarnings = FALSE)

class_plot <- class_rates %>% arrange(crashes_per_km)   # lowest first, so the highest ends up on top

draw_class_plot <- function() {
  par(mar = c(6, 9, 4, 2))
  bp <- barplot(class_plot$crashes_per_km,
                names.arg = class_plot$highway,
                horiz = TRUE, las = 1,
                col = adjustcolor("firebrick", 0.8),
                xlim = c(0, max(class_plot$crashes_per_km) * 1.35),
                xlab = "Crashes per km",
                main = paste("Crashes per km by road type:", network_city_name))
  text(class_plot$crashes_per_km, bp, pos = 4, cex = 0.8, xpd = NA,
       labels = paste0(round(class_plot$crashes_per_km, 1),
                       " (", round(class_plot$km), " km)"))
  mtext("Label: crashes per km (total road length). Street-segment crashes only; intersection crashes not included.",
        side = 1, line = 4.5, cex = 0.65, adj = 0)
}

png("figures/crashes_per_km_by_road_type.png", width = 1600, height = 1000, res = 200)
draw_class_plot()                                                   
invisible(dev.off())

# calculate risk relative to other roads with same type
# smoothing factor is applied to avoid weirdness with extreme values
smoothing <- 0.5
edges_sf$rel_risk  <- (edges_sf$n_crashes + smoothing) / (edges_sf$expected + smoothing)


# remove outliers for edges
cap                <- quantile(edges_sf$rel_risk, 0.95)
edges_sf$risk_norm <- pmin(edges_sf$rel_risk, cap) / cap

# remove outliers for nodes
q         <- quantile(node_crashes[node_crashes > 0], 0.95)
node_norm <- pmin(node_crashes, q) / q

# adds a baseline distance to each edge, accounts for short roads receiving very low risk
min_dist <- 100
# cost = risk-inflated distance + penalty from the intersections at each end
edges_sf$cost <- edges_sf$weight * (1 + edges_sf$risk_norm) +
  min_dist * (node_norm[edges_sf$from] + node_norm[edges_sf$to]) / 2

# Attach everything to the igraph object (weight = distance, cost = risk-adjusted)
E(g)$n_crashes <- edges_sf$n_crashes
E(g)$rel_risk  <- edges_sf$rel_risk
E(g)$risk_norm <- edges_sf$risk_norm
E(g)$cost      <- edges_sf$cost
V(g)$node_crashes <- node_crashes
V(g)$node_norm    <- node_norm

# ROUTING

# find the node where two named streets meet.
# name: "ROAD1 & ROAD2" (order shouldn't matter)
# this function got generous help from Deepseek Flash V4.1
find_intersection <- function(name) {
  parts <- str_split(name, "\\s*&\\s*|\\s+and\\s+", simplify = TRUE) %>% as.character()
  if (length(parts) != 2)
    stop("Use the form \"ROAD1 & ROAD2\"; got '", name, "'.")

  s <- clean_name(parts[1])
  x <- clean_name(parts[2])
  hits <- base::intersect(nodes_by_name[[s]], nodes_by_name[[x]])

  if (length(hits) == 0) {
    known <- names(nodes_by_name)
    for (nm in c(s, x)) {
      if (!nm %in% known)
        message("'", nm, "' not found. Close matches: ",
                paste(head(agrep(nm, known, value = TRUE), 5), collapse = ", "))
    }
    stop("No intersection found for '", name, "'.")
  }
  hits[1]
}

route_nodes <- function(from_node, to_node, weights = c("cost", "weight", "balanced"), lambda = 0.5) {
  weights <- match.arg(weights)

  w <- switch(weights,
    weight   = E(g)$weight,
    cost     = E(g)$cost,
    balanced = (1 - lambda) * E(g)$weight + lambda * E(g)$cost
  )

  p <- shortest_paths(g, from_node, to_node, weights = w, output = "both")
  e <- as.integer(p$epath[[1]])
  v <- as.integer(p$vpath[[1]])

  list(epath = e, vpath = v,
       from_node = from_node, to_node = to_node,
       distance_m = sum(E(g)$weight[e]),
       total_cost = sum(w[e]))
}

# same as above but takes "ROAD1 & ROAD2" names
find_route <- function(from, to, weights = c("cost", "weight", "balanced"), lambda = 0.5) {
  r <- route_nodes(find_intersection(from), find_intersection(to), weights, lambda)
  r$edges <- edges_sf[r$epath, ]
  r
}

# GRAPHS!

# road network coloured by road type
road_group <- sub("_link$", "", edges_sf$highway)   # ramps share their parent road's colour

road_colours <- c(motorway = "#D55E00", trunk = "#CC79A7", primary = "#E69F00",
                  secondary = "#009E73", tertiary = "#0072B2", unclassified = "#56B4E9",
                  residential = "grey60", living_street = "grey85", service = "grey85")
road_widths  <- c(motorway = 3, trunk = 3, primary = 2.5, secondary = 2, tertiary = 1.5,
                  unclassified = 1, residential = 0.5, living_street = 0.5, service = 0.3)

edge_col <- unname(road_colours[road_group]); edge_col[is.na(edge_col)] <- "grey85"
edge_wid <- unname(road_widths[road_group]);  edge_wid[is.na(edge_wid)] <- 0.3

# Layout: node positions in metres, centred and shrunk to igraph's -1 to 1 area
nxy <- st_coordinates(nodes_sf)
lx  <- nxy[, 1] - mean(range(nxy[, 1]))
ly  <- nxy[, 2] - mean(range(nxy[, 2]))

# CHECKS
vcount(g); ecount(g)
summary(E(g)$weight)
class_rates

