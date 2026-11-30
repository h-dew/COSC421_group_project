#' COSC 421 Car Crash Safety Project- Network structure script (RQ3).
#'
#' Input : dataset/clean/graphs.rds  (from network.R)
#'
#' Output: figures/degree_distribution.png
#'
#' -Components and largest component size
#' -Degree distribution, Kelowna vs Kamloops
#' -Average path length and clustering coefficient
#' -Compares them to a random network of the same size (Lecture 13)
#' -Top 5 intersections by crashes
#'

library(igraph)

graphs <- readRDS("dataset/clean/graphs.rds")
g_kel  <- graphs$kelowna
g_kam  <- graphs$kamloops

dir.create("figures", showWarnings = FALSE)


# Components and largest component size:

count_components(g_kel)
count_components(g_kam)

main_kel <- largest_component(g_kel)
main_kam <- largest_component(g_kam)

# % of intersections in the largest component
100 * vcount(main_kel) / vcount(g_kel)
100 * vcount(main_kam) / vcount(g_kam)

# % of crashes in the largest component
100 * sum(V(main_kel)$n_crashes) / sum(V(g_kel)$n_crashes)
100 * sum(V(main_kam)$n_crashes) / sum(V(g_kam)$n_crashes)

# Isolated intersections (no edges at all)
sum(degree(g_kel) == 0)
sum(degree(g_kam) == 0)


# Degree distribution, Kelowna vs Kamloops:

deg_kel <- degree(g_kel)
deg_kam <- degree(g_kam)

table(deg_kel)
table(deg_kam)

# Percentage of intersections with each degree (so the two cities can be compared even though Kelowna is bigger)
# factor(..., levels = 0:7) makes sure both cities have the same degrees listed, even if one has none of them
pct_kel <- 100 * table(factor(deg_kel, levels = 0:7)) / vcount(g_kel)
pct_kam <- 100 * table(factor(deg_kam, levels = 0:7)) / vcount(g_kam)

png("figures/degree_distribution.png", width = 1600, height = 1100, res = 200)
barplot(rbind(pct_kel, pct_kam), beside = TRUE,
        col = c("cornflowerblue", "goldenrod2"),  
        border = NA,
        xlab = "Degree (number of neighbouring intersections)",
        ylab = "% of intersections",
        main = "Degree distribution, Kelowna vs Kamloops")
legend("topright", legend = c("Kelowna", "Kamloops"),
       fill = c("#0072B2", "#E69F00"), border = NA, bty = "n")
invisible(dev.off())


# Average path length:
# Only on the largest component, since there's no path between two separate ones
# links => how many intersections you pass
# km => edge weight

mean_distance(main_kel) # in links
mean_distance(main_kel, weights = E(main_kel)$km) # in km
diameter(main_kel) # longest shortest path, in links

mean_distance(main_kam)
mean_distance(main_kam, weights = E(main_kam)$km)
diameter(main_kam)


# Clustering coefficient:

transitivity(g_kel, type = "global")
transitivity(g_kam, type = "global")


# Random network with the same number of nodes and edges, for comparison:

set.seed(42)
random_kel <- sample_gnm(n = vcount(g_kel), m = ecount(g_kel))
set.seed(42)
random_kam <- sample_gnm(n = vcount(g_kam), m = ecount(g_kam))

mean_distance(largest_component(random_kel))
transitivity(random_kel, type = "global")

mean_distance(largest_component(random_kam))
transitivity(random_kam, type = "global")

structure_table <- data.frame(
  City            = c("Kelowna", "Kamloops"),
  Components      = c(count_components(g_kel), count_components(g_kam)),
  Largest_pct     = round(100 * c(vcount(main_kel) / vcount(g_kel), vcount(main_kam) / vcount(g_kam)), 1),
  Avg_path_links  = round(c(mean_distance(main_kel), mean_distance(main_kam)), 2),
  Avg_path_km     = round(c(mean_distance(main_kel, weights = E(main_kel)$km),
                            mean_distance(main_kam, weights = E(main_kam)$km)), 2),
  Clustering      = round(c(transitivity(g_kel, type = "global"), transitivity(g_kam, type = "global")), 3),
  Random_path     = round(c(mean_distance(largest_component(random_kel)),
                            mean_distance(largest_component(random_kam))), 2),
  Random_clustering = round(c(transitivity(random_kel, type = "global"),
                              transitivity(random_kam, type = "global")), 4)
)
structure_table
#' Table represents structure of each network vs a random network of the same size


# Top 5 intersections by crashes:

top_kel <- order(V(g_kel)$n_crashes, decreasing = TRUE)[1:5]
data.frame(Intersection = V(g_kel)$label[top_kel],
           Crashes      = V(g_kel)$n_crashes[top_kel],
           Casualty     = V(g_kel)$casualty[top_kel],
           Degree       = deg_kel[top_kel],
           row.names    = NULL)

top_kam <- order(V(g_kam)$n_crashes, decreasing = TRUE)[1:5]
data.frame(Intersection = V(g_kam)$label[top_kam],
           Crashes      = V(g_kam)$n_crashes[top_kam],
           Casualty     = V(g_kam)$casualty[top_kam],
           Degree       = deg_kam[top_kam],
           row.names    = NULL)
