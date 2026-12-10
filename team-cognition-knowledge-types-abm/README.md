# Team cognition and knowledge types: an agent-based model

R code and simulation data for Chapter 5 of

Nols, T. (2027). *How autonomous technology shapes team adaptation* [Doctoral dissertation, Eindhoven University of Technology]. Chapter 5: 

## Contents

| Folder | |
|---|---|
| `model/` | Model. `parameters.R` lists all parameters; the defaults are the focal values. |
| `simulations/` | Focal design (4 conditions × 6 interdependence levels × 100 replications) and robustness checks (24 variants × 2 levels × 4 conditions × 200 replications) |
| `data/` | Simulation output used in the chapter |
| `analysis/` | Tables 5.2 and 5.3, super-additivity, robustness checks, figures |
| `figures/` | Figures 5.3, 5.4 and E1 |

## Reproduction

R 4.x, base packages only. Run all scripts from the repository root.

```
Rscript simulations/run_focal.R          # about 10 min on 2 cores
Rscript simulations/run_robustness.R     # about 3 h on 2 cores
Rscript analysis/analyze_focal.R
Rscript analysis/analyze_robustness.R
Rscript analysis/figures.R
```

The simulation scripts write to `simulations/output/`; the analysis scripts read `data/`. Seeds: environment 714270, agents 714270 + replication, task 714270 + 10000 × replication.

Single run:

```r
source("model/load_model.R")
out <- run_model(O_sharing = TRUE, P_sharing = FALSE, I_level = 0.8, seed_agents = 1, seed_task = 2)
```

## Attribution

Parts of the model are adapted from SiRJ (https://github.com/grandjam/SiRJ), GPL-3.0.

Grand, J. A. (2020). A general response process theory for situational judgment tests. *Journal of Applied Psychology, 105*(8), 819–862. https://doi.org/10.1037/apl0000468

## License

GPL-3.0
