# Settings and helpers for the simulation scripts. Run from the repository root.
source("model/load_model.R")
suppressMessages(library(parallel))

CONDITIONS <- data.frame(condition = c("Neither", "O-only", "P-only", "OxP"),
                         O_sharing = c(FALSE, TRUE, FALSE, TRUE),
                         P_sharing = c(FALSE, FALSE, TRUE, TRUE))
SEED <- 714270
CORES <- if (.Platform$OS.type == "windows") 1L else detectCores()
OUT_DIR <- "simulations/output"
dir.create(OUT_DIR, showWarnings = FALSE)

# Runs one cell of the design. Seeds depend only on the replication, so every
# replication faces the same environment, team and situations in all conditions,
# interdependence levels and parameter variants.
run_cell <- function(reps, I_level, condition, params = list()) {
  k <- match(condition, CONDITIONS$condition)
  rows <- mclapply(reps, function(r) {
    out <- do.call(run_model, c(params, list(
      O_sharing = CONDITIONS$O_sharing[k], P_sharing = CONDITIONS$P_sharing[k], I_level = I_level,
      seed_environment = SEED, seed_agents = SEED + r, seed_task = SEED + r * 10000)))
    data.frame(rep = r, I_level = I_level, condition = condition, out[MEASURES])
  }, mc.cores = CORES)
  do.call(rbind, rows)
}

append_csv <- function(x, file) {
  write.table(x, file, sep = ",", row.names = FALSE, col.names = !file.exists(file), append = file.exists(file))
}

# Cells already in the output file (used to resume an interrupted run)
finished <- function(file, cols) {
  if (!file.exists(file)) return(character(0))
  unique(do.call(paste, read.csv(file, colClasses = "character")[cols]))
}
