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

graphs <- readRDS("dataset/clean/graphs.rds")
g_kel  <- graphs$kelowna
g_kam  <- graphs$kamloops

dir.create("figures", showWarnings = FALSE)


# Louvain communities and modularity:

set.seed(42)
louvain_kel <- cluster_louvain(g_kel, weight = 1 / E(g_kel)$km)
set.seed(42)
louvain_kam <- cluster_louvain(g_kam, weight = 1 / E(g_kam)$km)

print("Num communities")
length(louvain_kel)       # number of communities
modularity(louvain_kel)
length(louvain_kam)
modularity(louvain_kam)


# Crash profile of each community, Kelowna:

nodes_kel <- data.frame(
  Community    = membership(louvain_kel),
  Intersection = V(g_kel)$label,
  Crashes      = V(g_kel)$n_crashes,
  Casualty     = V(g_kel)$casualty,
  Cyclist      = V(g_kel)$cyclist,
  Pedestrian   = V(g_kel)$pedestrian
)

# Add up the crashes in each community
comm_kel <- aggregate(cbind(Crashes, Casualty, Cyclist, Pedestrian) ~ Community, data = nodes_kel, FUN = sum)
comm_kel$Intersections   <- as.vector(table(nodes_kel$Community))
comm_kel$Crashes_per_int <- round(comm_kel$Crashes / comm_kel$Intersections, 1)
comm_kel$Casualty_pct    <- round(100 * comm_kel$Casualty   / comm_kel$Crashes, 1)
comm_kel$Cyclist_pct     <- round(100 * comm_kel$Cyclist    / comm_kel$Crashes, 1)
comm_kel$Pedestrian_pct  <- round(100 * comm_kel$Pedestrian / comm_kel$Crashes, 1)

# The intersection with the most crashes in each community (tells us what part of town it is)
for (c in comm_kel$Community) {
  in_comm <- nodes_kel[nodes_kel$Community == c, ]
  comm_kel$Worst[comm_kel$Community == c] <- in_comm$Intersection[which.max(in_comm$Crashes)]
}

# Top 5 communities by size
head(comm_kel[order(-comm_kel$Intersections), ], 5)

# Top 5 communities by crashes (to compare with the size ranking)
head(comm_kel[order(-comm_kel$Crashes), ], 5)

# City-wide %, to compare each community against
100 * sum(V(g_kel)$casualty)   / sum(V(g_kel)$n_crashes)
100 * sum(V(g_kel)$cyclist)    / sum(V(g_kel)$n_crashes)
100 * sum(V(g_kel)$pedestrian) / sum(V(g_kel)$n_crashes)


# Crash profile of each community, Kamloops:

nodes_kam <- data.frame(
  Community    = membership(louvain_kam),
  Intersection = V(g_kam)$label,
  Crashes      = V(g_kam)$n_crashes,
  Casualty     = V(g_kam)$casualty,
  Cyclist      = V(g_kam)$cyclist,
  Pedestrian   = V(g_kam)$pedestrian
)

comm_kam <- aggregate(cbind(Crashes, Casualty, Cyclist, Pedestrian) ~ Community, data = nodes_kam, FUN = sum)
comm_kam$Intersections   <- as.vector(table(nodes_kam$Community))
comm_kam$Crashes_per_int <- round(comm_kam$Crashes / comm_kam$Intersections, 1)
comm_kam$Casualty_pct    <- round(100 * comm_kam$Casualty   / comm_kam$Crashes, 1)
comm_kam$Cyclist_pct     <- round(100 * comm_kam$Cyclist    / comm_kam$Crashes, 1)
comm_kam$Pedestrian_pct  <- round(100 * comm_kam$Pedestrian / comm_kam$Crashes, 1)

for (c in comm_kam$Community) {
  in_comm <- nodes_kam[nodes_kam$Community == c, ]
  comm_kam$Worst[comm_kam$Community == c] <- in_comm$Intersection[which.max(in_comm$Crashes)]
}

head(comm_kam[order(-comm_kam$Intersections), ], 5)
head(comm_kam[order(-comm_kam$Crashes), ], 5)

100 * sum(V(g_kam)$casualty)   / sum(V(g_kam)$n_crashes)
100 * sum(V(g_kam)$cyclist)    / sum(V(g_kam)$n_crashes)
100 * sum(V(g_kam)$pedestrian) / sum(V(g_kam)$n_crashes)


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



