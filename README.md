An Analysis of ICBC Reported Collisions in Kelowna and Kamloops From 2021-2025

## Group TODO
https://docs.google.com/document/d/1clrwau86hIw5MhiOIBvkLUQ2zzZhpDJunipdRWOybMo/edit?usp=sharing

# Folder Layout

 `/dataset/`               - Source data goes here, instructions are in `.txt` file in this directory
 
 `/dataset/clean`          - cleaned/processed data

 `/figures/`               - plots

 `/figures/examples/`      - pregenerated plots


# File descriptions
  - `main.R`.                  - Calls the rest of the scripts. Performs entire analysis from start to end. Output is in R command line and `/figures/`
## Preprocessing
  - `data_cleaning.R`.        - Keeps the columns needed, filters to Kelowna and Kamloops (2021-2025), cleans street names, and creates an intersection ID for each crash. Checks totals against the ICBC dashboard, outputs to dataset/clean/crashes_kel_kam.csv

  - `network.R`.              - Contains basic metrics (size, density, degree) and network maps. Builds one network per city (n = intersections (with crash totals), m = neighbouring 

## Analysis

  - `centrality.R`.           - RQ1: betweenness, closeness, eigenvector and Katz, the top 5 for each, and how each one correlates with crashes. Outputs figures/betweenness_vs_crashes.png.
  
  - `communities.R`.          - RQ2: Louvain communities and modularity, top 5 communities by size with their crash profile (% casualty, cyclist, pedestrian), and community maps. Outputs figures/communities_kelowna.png and communities_kamloops.png.
  
  - `metrics.R`.              - RQ3: components, degree distribution, average path length, clustering, comparison to a random network of the same size, and top 5 intersections by crashes. Outputs figures/degree_distribution.png

### Safest Path
  - `streetmap.R`             - Downloads OSM data and creates graph using `sf` objects. Finds collision rate given road type and places collisions/km onto edges. Total collision count per intersection is recorded and used to generate risk value for nodes. Has functions for finding paths between 2 intersections.
    
  - `find_safe_path.R`.       - Generates appropriate output for our analysis from `streetmap.R`. Finds the shortest, balanced and safest route (Dijkstra) for 3 trips: UBCO to Downtown, UBCO to Kelowna General Hospital, and Okanagan College to Downtown. Outputs figures/route_*.png.


