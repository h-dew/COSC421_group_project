#' COSC 421 Car Crash Safety Project- Community detection script (RQ2).
#'
#' Input : dataset/clean/graphs.rds  (from network.R)
#'
#' Output: figures/communities_kelowna.png, figures/communities_kamloops.png
#'
#' What this does:
#' -Louvain communities and modularity (same as Assignment 6)
#' -Top 5 communities by size, with their crash profile
#'  (crashes, crashes per intersection, % casualty, % cyclist, % pedestrian)
#' -Community map (top 5 in colour, the rest in grey)
#'
#' Since our edge weight is distance (km), and Louvain => longer road 
#' = STRONGER link, I made sure there are no weights.
#' 

library(igraph)

build_communities <- function(g_city){
  # Fixing the seed makes results reproducible
  set.seed(42)
  louvain_city <- cluster_louvain(g_city, weight = 1 / E(g_city)$km) 
  # Inverse of distance is used as weight, since higher values indicate connectivity

  cat(sprintf("Number of communites: %d, modularity: %f.2", length(louvain_city), modularity(louvain_city)))

  # Crash profile of each community

  # The factor with which casualty counts are multiplied by for the adjusted crashes
  casualty_w <- 3

  nodes_city <- data.frame(
    Community    = membership(louvain_city),
    Intersection = V(g_city)$label,
    Crashes      = V(g_city)$n_crashes, 
    Casualty     = V(g_city)$casualty,
    Cyclist      = V(g_city)$cyclist,
    Pedestrian   = V(g_city)$pedestrian,
    Crashes_adj  = V(g_city)$casualty * casualty_w + V(g_city)$n_crashes
  )

  # Add up the crashes in each community
  comm_city <- aggregate(cbind(Crashes, Casualty, Cyclist, Pedestrian) ~ Community, data = nodes_city, FUN = sum)
  comm_city$Intersections   <- as.vector(table(nodes_city$Community))
  comm_city$Crashes_per_int <- round(comm_city$Crashes / comm_city$Intersections, 1)
  comm_city$Casualty_pct    <- round(100 * comm_city$Casualty   / comm_city$Crashes, 1)
  comm_city$Cyclist_pct     <- round(100 * comm_city$Cyclist    / comm_city$Crashes, 1)
  comm_city$Pedestrian_pct  <- round(100 * comm_city$Pedestrian / comm_city$Crashes, 1)
  print(head(comm_city))

  # The intersection with the most crashes in each community (tells us what part of town it is)
  for (c in comm_city$Community) {
    in_comm <- nodes_city[nodes_city$Community == c, ]
    comm_city$Worst[comm_city$Community == c] <- in_comm$Intersection[which.max(in_comm$Crashes_adj)]
  }

  # Top 5 communities by size
  head(comm_city[order(comm_city$Intersections), ], 5)

  # Top 5 communities by adjusted crashes (to compare with the size ranking)
  head(comm_city[order(comm_city$Crashes_adj, decreasing=TRUE), ], 5)

  # City-wide %, to compare each community against
  cat(sprintf("Percentage of crashes with casualty: %.2f \n", 100 * sum(V(g_city)$casualty)   / sum(V(g_city)$n_crashes)))
  cat(sprintf("Percentage of cyclist crashes: %.2f \n", 100 * sum(V(g_city)$cyclist)    / sum(V(g_city)$n_crashes)))
  cat(sprintf("Percentage of pedestrian crashes: %.2f \n" ,100 * sum(V(g_city)$pedestrian) / sum(V(g_city)$n_crashes)))

  return(louvain_city)
}

# Import data and pass to community generator function

graphs <- readRDS("dataset/clean/graphs.rds")
g_kel  <- graphs$kelowna
g_kam  <- graphs$kamloops

# Prepare figures directory if it doesn't already exist

dir.create("figures", showWarnings = FALSE)

# Louvain communities and modularity:

message("Building louvain communites for Kelowna")
louvain_kel <- build_communities(g_kel)
message("Building louvain communities for Kamloops")
louvain_kam <- build_communities(g_kam)


# Community maps:

# Map layout: longitude/latitude turned into km (so the map keeps its real shape),
# centred, then shrunk to fit igraph's plot area (-1 to 1)
x <- (V(g_kel)$lon - mean(V(g_kel)$lon)) * 111 * cos(mean(V(g_kel)$lat) * pi / 180)
y <- (V(g_kel)$lat - mean(V(g_kel)$lat)) * 111
x <- x - mean(range(x))
y <- y - mean(range(y))
map_kel <- cbind(x, y) / max(abs(c(x, y)))

x <- (V(g_kam)$lon - mean(V(g_kam)$lon)) * 111 * cos(mean(V(g_kam)$lat) * pi / 180)
y <- (V(g_kam)$lat - mean(V(g_kam)$lat)) * 111
x <- x - mean(range(x))
y <- y - mean(range(y))
map_kam <- cbind(x, y) / max(abs(c(x, y)))

# Colours for the 5 biggest communities, everything else grey
top5_colours <- c("goldenrod1", "cornflowerblue", "seagreen3", "hotpink1", "darkorange1")

top5_kel <- as.integer(names(sort(sizes(louvain_kel), decreasing = TRUE))[1:5])
colour_kel <- rep("grey80", vcount(g_kel))
for (i in 1:5) colour_kel[membership(louvain_kel) == top5_kel[i]] <- top5_colours[i]

png("figures/communities_kelowna.png", width = 1600, height = 1800, res = 200)
par(mar = c(5, 1, 3, 1))   # extra space at the bottom for the legend
plot(g_kel, layout = map_kel, rescale = FALSE,
     vertex.size = 1.5,
     vertex.label = NA,
     vertex.color = colour_kel,
     vertex.frame.color = NA,
     edge.color = "grey70",
     main = "Kelowna - 5 largest Louvain communities")
legend(x = 0, y = -1.05, xjust = 0.5, yjust = 1, xpd = NA, ncol = 2, bty = "n", cex = 0.7,
       legend = paste0("Community ", top5_kel, " (", sizes(louvain_kel)[top5_kel], " intersections)"),
       pch = 16, col = top5_colours)
invisible(dev.off())

top5_kam <- as.integer(names(sort(sizes(louvain_kam), decreasing = TRUE))[1:5])
colour_kam <- rep("grey80", vcount(g_kam))
for (i in 1:5) colour_kam[membership(louvain_kam) == top5_kam[i]] <- top5_colours[i]

png("figures/communities_kamloops.png", width = 1600, height = 1800, res = 200)
par(mar = c(5, 1, 3, 1))
plot(g_kam, layout = map_kam, rescale = FALSE,
     vertex.size = 1.5,
     vertex.label = NA,
     vertex.color = colour_kam,
     vertex.frame.color = NA,
     edge.color = "grey70",
     main = "Kamloops - 5 largest Louvain communities")
legend(x = 0, y = -1.05, xjust = 0.5, yjust = 1, xpd = NA, ncol = 2, bty = "n", cex = 0.7,
       legend = paste0("Community ", top5_kam, " (", sizes(louvain_kam)[top5_kam], " intersections)"),
       pch = 16, col = top5_colours)
invisible(dev.off())



