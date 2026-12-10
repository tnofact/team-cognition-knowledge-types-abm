# Focal design: 4 sharing conditions x 6 levels of task interdependence x 100 replications.
# Run from the repository root:  Rscript simulations/run_focal.R
# Output: simulations/output/focal_results.csv

source("simulations/simulate.R")
OUT <- file.path(OUT_DIR, "focal_results.csv")

for (I in c(0.3, 0.4, 0.5, 0.6, 0.7, 0.8)) for (cond in CONDITIONS$condition) {
  if (paste(I, cond) %in% finished(OUT, c("I_level", "condition"))) next
  append_csv(run_cell(1:100, I, cond), OUT)
  message(format(Sys.time(), "%H:%M"), "  I = ", I, "  ", cond)
}
