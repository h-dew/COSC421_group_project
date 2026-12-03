#' COSC 421 Car Crash Safety Project - Centrality script (RQ1).
#'
#' Input : dataset/clean/graphs.rds (from network.R)
#'
#' Output: figures/betweenness_vs_crashes.png
#'
#' -Betweenness, closeness, eigenvector and Katz centrality, and the top 5 for each
#' -Checks if the most central intersections are also the ones with the most crashes
#'
#' Largest component is considered only, since closeness and eigenvector
#' don't work well with unconnected parts of the network.
#' Betweenness and closeness use km as the weight (shortest path = shortest distance).
#' Eigenvector and Katz have no weights since km is a distance, so a bigger number ="stronger" link, which is wrong.
#'

library(igraph)

graphs <- readRDS("dataset/clean/graphs.rds")
main_kel <- largest_component(graphs$kelowna)
main_kam <- largest_component(graphs$kamloops)

dir.create("figures", showWarnings = FALSE)


# Kelowna:

btw_kel <- betweenness(main_kel, weights = E(main_kel)$km)
clo_kel <- closeness(main_kel, weights = E(main_kel)$km)
eig_kel <- eigen_centrality(main_kel)$vector

# alpha_centrality() w/ exo = beta === Katz
# alpha < than 1 / (largest eigenvalue)
lambda_kel <- eigen_centrality(main_kel)$value
katz_kel   <- alpha_centrality(main_kel, alpha = 0.9 / lambda_kel, exo = 1)

cent_kel <- data.frame(
  Intersection = V(main_kel)$label,
  Crashes      = V(main_kel)$n_crashes,
  Degree       = degree(main_kel),
  Betweenness  = round(btw_kel),
  Closeness    = signif(clo_kel, 3),
  Eigen        = round(eig_kel, 4),
  Katz         = round(katz_kel, 2),
  row.names    = NULL
)

# Top 5 for each centrality

head(cent_kel[order(-cent_kel$Betweenness), ], 5)
head(cent_kel[order(-cent_kel$Closeness), ], 5)
head(cent_kel[order(-cent_kel$Eigen), ], 5)
head(cent_kel[order(-cent_kel$Katz), ], 5)


# Kamloops:

btw_kam <- betweenness(main_kam, weights = E(main_kam)$km)
clo_kam <- closeness(main_kam, weights = E(main_kam)$km)
eig_kam <- eigen_centrality(main_kam)$vector

lambda_kam <- eigen_centrality(main_kam)$value
katz_kam   <- alpha_centrality(main_kam, alpha = 0.9 / lambda_kam, exo = 1)

cent_kam <- data.frame(
  Intersection = V(main_kam)$label,
  Crashes      = V(main_kam)$n_crashes,
  Degree       = degree(main_kam),
  Betweenness  = round(btw_kam),
  Closeness    = signif(clo_kam, 3),
  Eigen        = round(eig_kam, 4),
  Katz         = round(katz_kam, 2),
  row.names    = NULL
)

head(cent_kam[order(-cent_kam$Betweenness), ], 5)
head(cent_kam[order(-cent_kam$Closeness), ], 5)
head(cent_kam[order(-cent_kam$Eigen), ], 5)
head(cent_kam[order(-cent_kam$Katz), ], 5)


# Do central intersections have more crashes?

# We can change Spearman to smth else, but it was recommended bc the current crash counts are pretty skewed.
# (Median around 1/2, but a few intersections have hundreds of crashes)
# approx. 1 = more central = more crashes
# approx. 0 = no relationship

cor_table <- data.frame(
  Measure  = c("Degree", "Betweenness", "Closeness", "Eigenvector", "Katz"),
  Kelowna  = round(c(cor(cent_kel$Degree, cent_kel$Crashes, method = "spearman"),
                     cor(cent_kel$Betweenness, cent_kel$Crashes, method = "spearman"),
                     cor(cent_kel$Closeness, cent_kel$Crashes, method = "spearman"),
                     cor(cent_kel$Eigen, cent_kel$Crashes, method = "spearman"),
                     cor(cent_kel$Katz, cent_kel$Crashes, method = "spearman")), 3),
  Kamloops = round(c(cor(cent_kam$Degree, cent_kam$Crashes, method = "spearman"),
                     cor(cent_kam$Betweenness, cent_kam$Crashes, method = "spearman"),
                     cor(cent_kam$Closeness, cent_kam$Crashes, method = "spearman"),
                     cor(cent_kam$Eigen, cent_kam$Crashes, method = "spearman"),
                     cor(cent_kam$Katz, cent_kam$Crashes, method = "spearman")), 3)
)
cor_table

# p-value for betweenness
cor.test(cent_kel$Betweenness, cent_kel$Crashes, method = "spearman", exact = FALSE)
cor.test(cent_kam$Betweenness, cent_kam$Crashes, method = "spearman", exact = FALSE)

# Are the top 10 crash intersections also the top 10 by betweenness?
top10_crashes_kel <- cent_kel$Intersection[order(-cent_kel$Crashes)][1:10]
top10_btw_kel <- cent_kel$Intersection[order(-cent_kel$Betweenness)][1:10]
intersect(top10_crashes_kel, top10_btw_kel)

top10_crashes_kam <- cent_kam$Intersection[order(-cent_kam$Crashes)][1:10]
top10_btw_kam <- cent_kam$Intersection[order(-cent_kam$Betweenness)][1:10]
intersect(top10_crashes_kam, top10_btw_kam)


# Betweenness vs crashes plot

png("figures/betweenness_vs_crashes.png", width = 2000, height = 1000, res = 200)
options(scipen = 10)
par(mfrow = c(1, 2))

plot(cent_kel$Betweenness + 1, cent_kel$Crashes, log = "xy", # +1 since otherwise 0 betweenness intersections were hidden
     pch = 16, col = adjustcolor("firebrick", 0.35),
     xlab = "Betweenness + 1 (log scale)", ylab = "Crashes, 2021-2025 (log scale)",
     main = "Kelowna")

plot(cent_kam$Betweenness + 1, cent_kam$Crashes, log = "xy",
     pch = 16, col = adjustcolor("firebrick", 0.35),
     xlab = "Betweenness + 1 (log scale)", ylab = "Crashes, 2021-2025 (log scale)",
     main = "Kamloops")

invisible(dev.off())
