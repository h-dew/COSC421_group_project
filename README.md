# COSC421_group_project
## Group TODO
https://docs.google.com/document/d/1clrwau86hIw5MhiOIBvkLUQ2zzZhpDJunipdRWOybMo/edit?usp=sharing

# Project Layout
ROUGH LAYOUT DRAFT. FEEL FREE TO EDIT. Output files could also be in XML or RDS files

Tasks will be broken into separate scripts. These include:
  - `main.R`.                  - Calls the rest of the scripts. Performs entire analysis from start to end
    
  - `import_collisions.R`      - Imports collision data from the `/dataset/` folder. The data is cleaned and placed at `/data/cleaned/collisions.csv`
  - `analyze_collisions.R`     - Analyze collision data and generate collision risk values for intersections/roads. Output is placed at `/data/preprocessed/...`. 
    
  - `import_map.R`             - Imports roadway data from all cities listed in cleaned collision data. Only publicly-accessible roads for cars are included.  `/data/cleaned/road_map.csv`
  - `create_collision_map.R`   - Overlays collision risk values on map. Combined graph is placed in `/data/preprocessed/risk_map.csv`
    
  - `find_safe_path.R`.        - Allows users to find safest path between 2 given intersections.
  
  - `data_cleaning.R`.        - Keeps the columns needed, filters to Kelowna and Kamloops (2021-2025), cleans street names, and creates an intersection ID for each crash. Checks totals against the ICBC dashboard, outputs to dataset/clean/crashes_kel_kam.csv
  
  - `network.R`.              - Contains basic metrics (size, density, degree) and network maps. Builds one network per city (n = intersections (with crash totals), m = neighbouring intersections, same street). Weight = distance in km. Also includes crashes by month. Outputs nodes.csv, edges.csv, `graphs.rds`, network maps
  
  - `centrality.R`.           - RQ1: betweenness, closeness, eigenvector and Katz, the top 5 for each, and how each one correlates with crashes. Outputs figures/betweenness_vs_crashes.png.
  
  - `communities.R`.          - RQ2: Louvain communities and modularity, top 5 communities by size with their crash profile (% casualty, cyclist, pedestrian), and community maps. Outputs figures/communities_kelowna.png and communities_kamloops.png.
  
  - `metrics.R`.              - RQ3: components, degree distribution, average path length, clustering, comparison to a random network of the same size, and top 5 intersections by crashes. Outputs figures/degree_distribution.png
  
  - `safest_route.R`.         - Assigns per road crash-based risk weight and finds the shortest, balanced and safest route (Dijkstra) for 3 trips: UBCO to Downtown, UBCO to Kelowna General Hospital, and Okanagan College to Downtown. Outputs figures/route_*.png.

## Folder Layout

 `/dataset/`               - source data
 
 `/dataset/clean`          - clean data
 
 `/dataset/preprocessed/`  - preprocessed data
 
 `/output/`                - plots, report

 `/output/`                - plots

