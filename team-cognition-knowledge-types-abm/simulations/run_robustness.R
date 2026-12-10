# Robustness checks (Appendix E): 24 parameter variants and the focal model,
# each at task interdependence 0.3 and 0.8, 4 sharing conditions, 200 replications.
# Run from the repository root:  Rscript simulations/run_robustness.R
# Output: simulations/output/robustness_results.csv

source("simulations/simulate.R")
OUT <- file.path(OUT_DIR, "robustness_results.csv")

VARIANTS <- list(
  list("focal", "", list()),
  list("softmax_temperature", "5.0", list(softmax_temperature = 5)),
  list("softmax_temperature", "10.0", list(softmax_temperature = 10)),
  list("observation_prob", "0.30", list(observation_prob = 0.30)),
  list("observation_prob", "0.70", list(observation_prob = 0.70)),
  list("observation_error", "0.05", list(observation_error = 0.05)),
  list("observation_error", "0.20", list(observation_error = 0.20)),
  list("decode_fidelity", "0.70", list(decode_fidelity = 0.70)),
  list("decode_fidelity", "1.00", list(decode_fidelity = 1.00)),
  list("generalist_weight", "0.00", list(generalist_weight = 0)),
  list("generalist_weight", "1.00", list(generalist_weight = 1)),
  list("alpha", "0.00", list(alpha = 0.00, gamma_r = 1.00)),
  list("alpha", "0.25", list(alpha = 0.25, gamma_r = 0.75)),
  list("alpha", "0.75", list(alpha = 0.75, gamma_r = 0.25)),
  list("alpha", "1.00", list(alpha = 1.00, gamma_r = 0.00)),
  list("n_types", "6", list(n_types = 6)),
  list("n_types", "8", list(n_types = 8)),
  list("n_types", "12", list(n_types = 12)),
  list("n_types", "24", list(n_types = 24)),
  list("drift_rate", "0.00", list(drift_rate = 0)),
  list("drift_rate", "0.05", list(drift_rate = 0.05)),
  list("drift_rate", "0.20", list(drift_rate = 0.20)),
  list("drift_n_flip", "1", list(drift_n_flip = 1)),
  list("drift_n_flip", "3", list(drift_n_flip = 3)),
  list("shared_libraries", "TRUE", list(shared_libraries = TRUE))
)

for (v in VARIANTS) for (I in c(0.3, 0.8)) for (cond in CONDITIONS$condition) {
  if (paste(v[[1]], v[[2]], I, cond) %in% finished(OUT, c("parameter", "value", "I_level", "condition"))) next
  append_csv(data.frame(parameter = v[[1]], value = v[[2]], run_cell(1:200, I, cond, v[[3]])), OUT)
  message(format(Sys.time(), "%H:%M"), "  ", v[[1]], " ", v[[2]], "  I = ", I, "  ", cond)
}
