# Data

The CSV and RDA files contain the data used in the statistical analyses. The two ZIP archives provide the corresponding TSP instances in TSPLIB distance-matrix format.

## Main simulation

- `simulated_instances.csv`: spatial covariates and heuristic tour lengths for 150 simulated instances.
- `simulation_optima.csv`: optimal tour lengths. The analysis uses 148 instances satisfying the criterion SD >= 1.
- `source/data_clust.rda`, `source/data_hom.rda` and `source/data_reg.rda`: data for clustered, random and regular patterns, respectively.
- `source/results_concorde.xlsx`: optimal tour lengths obtained with Concorde or, for instances with at most 14 nodes, by dynamic programming.
- `main_simulation_tsp.zip`: the 148 TSP instances included in the analysis, in TSPLIB distance-matrix format.

## Cluster sensitivity

- `cluster_sensitivity.rda`: data and optimal tour lengths for the 360 instances used in script 04.
- `cluster_sensitivity_tsp.zip`: the corresponding 360 TSP instances.

## TSPLIB

- `tsplib_optima.csv`: optimal tour lengths and descriptors for 77 TSPLIB instances.
- `tsplib_coords.csv`: node coordinates used in the TSPLIB analysis.
