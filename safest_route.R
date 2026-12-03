#' COSC 421 Car Crash Safety Project- Safest route script.
#'
#' Input : dataset/clean/graphs.rds  (from network.R)
#'
#' Output: figures/route_ubco_downtown.png, figures/route_ubco_hospital.png, figures/route_college_downtown.png
#' 
#'-every edges gets crash-based risk weight
#' -gets 3 routes for each trip with Dijkstra's algorithm (shortest_paths() in igraph):
#' (shortest = least km, safest = fewest crashes passed, balanced = half distance, half crashes)
#' -compares how many extra km does a safer route cost vs. how many crashes does it avoid?
#'
#' TODO:
#' Problem: traffic volume. Currently, more crashes = more traffic (still no traffic data).

library(igraph)

graphs <- readRDS("dataset/clean/graphs.rds")
g <- graphs$kelowna

dir.create("figures", showWarnings = FALSE)


# Crash-based risk weight for edges:

# weight = risk = average crashes at the two intersections it connects.
# sum along route = the crashes at every intersection the route passes.
edge_ends <- ends(g, E(g), names = FALSE)
crashes   <- V(g)$n_crashes
E(g)$risk <- (crashes[edge_ends[, 1]] + crashes[edge_ends[, 2]]) / 2

# Balanced = divided by its average first, since diff. scales
# (a road is about 0.3 km, but an intersection can have 600 crashes).
E(g)$balanced <- 0.5 * E(g)$km / mean(E(g)$km) + 0.5 * E(g)$risk / mean(E(g)$risk)


# Trip start and end points (the closest intersection to each location):

ubco     <- which(V(g)$label == "ALUMNI AVE & UNIVERSITY WAY") # UBCO
downtown <- which(V(g)$label == "BERNARD AVE & WATER ST")
hospital <- which(V(g)$label == "PANDOSY ST & ROSE AVE") # Kelowna General 
college  <- which(V(g)$label == "GORDON DR & KLO RD") # Okanagan College 


# Shortest, balanced & safest route btwn two intersections
find_routes <- function(from, to) {
  list(shortest = shortest_paths(g, from, to, weights = E(g)$km,       output = "both"),
       balanced = shortest_paths(g, from, to, weights = E(g)$balanced, output = "both"),
       safest   = shortest_paths(g, from, to, weights = E(g)$risk,     output = "both"))
}

# km, intersections and crashes passed for each of the 3 routes
compare_routes <- function(routes) {
  data.frame(
    Route          = names(routes),
    Km             = sapply(routes, function(r) round(sum(E(g)$km[r$epath[[1]]]), 2)),
    Intersections  = sapply(routes, function(r) length(r$vpath[[1]])),
    Crashes_passed = sapply(routes, function(r) sum(V(g)$n_crashes[r$vpath[[1]]])),
    row.names      = NULL
  )
}


# Safest route (by risk) for each trip, and compare shortest vs. safest:
routes_ubco_downtown <- find_routes(ubco, downtown)
table_ubco_downtown  <- compare_routes(routes_ubco_downtown)

routes_ubco_hospital <- find_routes(ubco, hospital)
table_ubco_hospital  <- compare_routes(routes_ubco_hospital)

routes_college_downtown <- find_routes(college, downtown)
table_college_downtown  <- compare_routes(routes_college_downtown)

# Extra km and crashes avoided, compared to the shortest route (row 1)
table_ubco_downtown$Extra_km        <- table_ubco_downtown$Km - table_ubco_downtown$Km[1]
table_ubco_downtown$Crashes_avoided <- table_ubco_downtown$Crashes_passed[1] - table_ubco_downtown$Crashes_passed
table_ubco_downtown
#' Table: UBCO to Downtown

table_ubco_hospital$Extra_km        <- table_ubco_hospital$Km - table_ubco_hospital$Km[1]
table_ubco_hospital$Crashes_avoided <- table_ubco_hospital$Crashes_passed[1] - table_ubco_hospital$Crashes_passed
table_ubco_hospital
#' Table: UBCO to Kelowna General Hospital

table_college_downtown$Extra_km        <- table_college_downtown$Km - table_college_downtown$Km[1]
table_college_downtown$Crashes_avoided <- table_college_downtown$Crashes_passed[1] - table_college_downtown$Crashes_passed
table_college_downtown
#' Table: Okanagan College to Downtown


# Route maps:

# Map layout: longitude/latitude turned into km + centred + shrunk to fit igraph's plot area (-1 to 1)
x <- (V(g)$lon - mean(V(g)$lon)) * 111 * cos(mean(V(g)$lat) * pi / 180)
y <- (V(g)$lat - mean(V(g)$lat)) * 111
x <- x - mean(range(x))
y <- y - mean(range(y))
map_layout <- cbind(x, y) / max(abs(c(x, y)))

route_colour <- c(shortest = "#0072B2", balanced = "#E69F00", safest = "#009E73")
route_lty    <- c(shortest = 1,         balanced = 2,         safest = 3)

plot_routes <- function(routes, route_table, from, to, title, file) {
  # If routes share a road, the one drawn last is the one shown
  edge_colour <- rep("grey85", ecount(g))
  edge_width  <- rep(0.5, ecount(g))
  edge_lty    <- rep(1, ecount(g))
  for (r in names(routes)) {
    used <- routes[[r]]$epath[[1]]
    edge_colour[used] <- route_colour[r]
    edge_width[used]  <- 3
    edge_lty[used]    <- route_lty[r]
  }

  # Only label the start and end
  labels <- rep(NA, vcount(g))
  labels[c(from, to)] <- c("Start", "End")

  used_nodes <- unique(unlist(lapply(routes, function(r) r$vpath[[1]])))
  zoom_x <- range(map_layout[used_nodes, 1]) + c(-0.05, 0.05)
  zoom_y <- range(map_layout[used_nodes, 2]) + c(-0.05, 0.05)

  png(file, width = 1600, height = 1800, res = 200)
  par(mar = c(5, 1, 3, 1))   # extra space at the bottom for the legend
  plot(g, layout = map_layout, rescale = FALSE, xlim = zoom_x, ylim = zoom_y,
       vertex.size = 0.3,
       vertex.color = adjustcolor("firebrick", 0.3),
       vertex.frame.color = NA,
       vertex.label = labels, vertex.label.font = 2, vertex.label.color = "black", vertex.label.family = "sans",
       vertex.label.dist = 1,
       edge.color = edge_colour, edge.width = edge_width, edge.lty = edge_lty,
       main = title)
  legend(x = mean(zoom_x), y = zoom_y[1] - 0.02, xjust = 0.5, yjust = 1, xpd = NA, bty = "n", cex = 0.7,
         legend = paste0(route_table$Route, ": ", route_table$Km, " km, ",
                         route_table$Crashes_passed, " crashes at intersections passed"),
         col = route_colour, lty = route_lty, lwd = 3)
  invisible(dev.off())
}

plot_routes(routes_ubco_downtown, table_ubco_downtown, ubco, downtown,
            "UBCO to Downtown", "figures/route_ubco_downtown.png")
plot_routes(routes_ubco_hospital, table_ubco_hospital, ubco, hospital,
            "UBCO to Kelowna General Hospital", "figures/route_ubco_hospital.png")
plot_routes(routes_college_downtown, table_college_downtown, college, downtown,
            "Okanagan College to Downtown", "figures/route_college_downtown.png")
