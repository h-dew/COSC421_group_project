#' COSC 421 Car Crash Safety Project- Safest route script.
#'
#' Input : None, just runs functions inside streetmap.r and shows map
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
library(sf)

source("streetmap.r")

dir.create("figures", showWarnings = FALSE)


# Trip start and end points (the intersection where the two streets meet):
ubco     <- find_intersection("ALUMNI AVE & UNIVERSITY WAY") # UBCO
downtown <- find_intersection("BERNARD AVE & WATER ST")
hospital <- find_intersection("PANDOSY ST & ROSE AVE")       # Kelowna General
college  <- find_intersection("GORDON DR & KLO RD")          # Okanagan College


# Shortest, balanced & safest route btwn two intersections
find_routes <- function(from, to) {
  list(shortest = route_nodes(from, to, "weight"),
       balanced = route_nodes(from, to, "balanced"),
       safest   = route_nodes(from, to, "cost"))
}

# km, intersections and crashes passed for each of the 3 routes
# (crashes at the intersections on the route + crashes allocated to its segments)
compare_routes <- function(routes) {
  data.frame(
    Route          = names(routes),
    Km             = sapply(routes, function(r) round(r$distance_m / 1000, 2)),
    Intersections  = sapply(routes, function(r) length(r$vpath)),
    Crashes_passed = sapply(routes, function(r)
      round(sum(V(g)$node_crashes[r$vpath]) + sum(E(g)$n_crashes[r$epath]), 1)),
    row.names      = NULL
  )
}

# Extra km and crashes avoided, compared to the shortest route (row 1)
add_comparison <- function(tbl) {
  tbl$Extra_km        <- round(tbl$Km - tbl$Km[1], 2)
  tbl$Crashes_avoided <- tbl$Crashes_passed[1] - tbl$Crashes_passed
  tbl
}


# Safest route (by risk) for each trip, and compare shortest vs. safest:
routes_ubco_downtown <- find_routes(ubco, downtown)
table_ubco_downtown  <- add_comparison(compare_routes(routes_ubco_downtown))
table_ubco_downtown
#' Table: UBCO to Downtown

routes_ubco_hospital <- find_routes(ubco, hospital)
table_ubco_hospital  <- add_comparison(compare_routes(routes_ubco_hospital))
table_ubco_hospital
#' Table: UBCO to Kelowna General Hospital

routes_college_downtown <- find_routes(college, downtown)
table_college_downtown  <- add_comparison(compare_routes(routes_college_downtown))
table_college_downtown
#' Table: Okanagan College to Downtown


# Route maps:

xy <- st_coordinates(nodes_sf)   # node positions in metres (BC Albers)

route_colour <- c(shortest = "#0072B2", balanced = "#E69F00", safest = "#009E73")
route_lty    <- c(shortest = 1,         balanced = 2,         safest = 3)

plot_routes <- function(routes, route_table, from, to, title, file) {
  # Zoom to the area the routes cover, with a margin
  used_nodes <- unique(unlist(lapply(routes, function(r) r$vpath)))
  xr  <- range(xy[used_nodes, 1]); yr <- range(xy[used_nodes, 2])
  pad <- max(diff(xr), diff(yr)) * 0.1
  xr  <- xr + c(-pad, pad);        yr <- yr + c(-pad, pad)

  # Only draw what falls in the window
  in_win <- xy[, 1] >= xr[1] & xy[, 1] <= xr[2] & xy[, 2] >= yr[1] & xy[, 2] <= yr[2]
  keep   <- in_win[edges_sf$from] | in_win[edges_sf$to]

  png(file, width = 1600, height = 1800, res = 200)
  par(mar = c(5, 1, 3, 1))   # extra space at the bottom for the legend
  plot(NA, xlim = xr, ylim = yr, asp = 1, axes = FALSE, xlab = "", ylab = "", main = title)

  # Grey road network and intersections
  plot(st_geometry(edges_sf)[keep], col = "grey85", lwd = 0.5, add = TRUE)
  points(xy[in_win, 1], xy[in_win, 2], pch = 16, cex = 0.3, col = adjustcolor("firebrick", 0.3))

  # If routes share a road, the one drawn last is the one shown
  for (r in names(routes)) {
    plot(st_geometry(edges_sf)[routes[[r]]$epath],
         col = route_colour[[r]], lwd = 3, lty = route_lty[[r]], add = TRUE)
  }

  # Only label the start and end
  points(xy[c(from, to), 1], xy[c(from, to), 2], pch = 16, cex = 1)
  text(xy[c(from, to), 1], xy[c(from, to), 2], labels = c("Start", "End"),
       font = 2, pos = 3, cex = 0.8)

  usr <- par("usr")
  legend(x = mean(usr[1:2]), y = usr[3] - 0.02 * diff(usr[3:4]),
         xjust = 0.5, yjust = 1, xpd = NA, bty = "n", cex = 0.7,
         legend = paste0(route_table$Route, ": ", route_table$Km, " km, ",
                         route_table$Crashes_passed, " crashes passed"),
         col = route_colour, lty = route_lty, lwd = 3)
  invisible(dev.off())
}

plot_routes(routes_ubco_downtown, table_ubco_downtown, ubco, downtown,
            "UBCO to Downtown", "figures/route_ubco_downtown.png")
plot_routes(routes_ubco_hospital, table_ubco_hospital, ubco, hospital,
            "UBCO to Kelowna General Hospital", "figures/route_ubco_hospital.png")
plot_routes(routes_college_downtown, table_college_downtown, college, downtown,
            "Okanagan College to Downtown", "figures/route_college_downtown.png")
