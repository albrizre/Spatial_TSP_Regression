# Data

This folder contains the data used in the statistical analyses and two archives of TSP instances.

## Main simulation

- `simulated_instances.csv`: spatial covariates and heuristic tour lengths for the 150 generated instances, including the seven clustered instances redrawn during revision.
- `simulation_optima.csv`: optimal tour lengths. The analyses retain 148 instances with SD >= 1; `clust_ins_3` and `clust_ins_7` are excluded.
- `source/data_clust.rda`, `source/data_hom.rda`, `source/data_reg.rda`: archived simulation data. The clustered file includes the seven redrawn instances.
- `source/results_concorde.xlsx`: optimal tour lengths from Concorde.
- `main_simulation_tsp.zip`: the 148 analyzed TSP instances in TSPLIB distance-matrix format. Of these, 41 clustered instances were reconstructed from saved point coordinates; the remaining 107 were recovered from archived TSP files.

## Cluster sensitivity

- `cluster_sensitivity.rda`: archived summary data and exact tour lengths for 360 instances, used by script 04.
- `cluster_sensitivity_tsp.zip`: the corresponding 360 TSP instances in TSPLIB distance-matrix format.

## TSPLIB

- `tsplib_optima.csv`: archived data and optimal lengths for the 77 analyzed instances.
- `tsplib_coords.csv`: node coordinates used in the TSPLIB analysis.

The `.tsp` archives contain distance matrices rather than point coordinates. The statistical analyses use the archived spatial covariates. Scripts 01 and 03 generate new instances following the study designs, but random point patterns may differ across versions of R and spatstat.
