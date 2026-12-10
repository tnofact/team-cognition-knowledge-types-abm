# Robustness checks (Appendix E, Figure E1): super-additivity (SA) of team performance
# at task interdependence 0.3 and 0.8 and its increase, for each parameter variant.
# Run from the repository root:  Rscript analysis/analyze_robustness.R
# Output: analysis/output/robustness.csv

OUT <- "analysis/output"
dir.create(OUT, showWarnings = FALSE)
d <- read.csv("data/robustness_results.csv", colClasses = c(value = "character"))
d$variant <- paste(d$parameter, d$value)

ci <- function(x) { tt <- t.test(x); c(mean(x), tt$conf.int) }
sa_by_rep <- function(x) {
  w <- reshape(x[, c("rep", "condition", "performance")], idvar = "rep", timevar = "condition", direction = "wide")
  data.frame(rep = w$rep, SA = w$performance.OxP - w$`performance.O-only` - w$`performance.P-only` + w$performance.Neither)
}

rb <- do.call(rbind, lapply(unique(d$variant), function(v) {
  x <- d[d$variant == v, ]
  m <- merge(sa_by_rep(x[x$I_level == 0.3, ]), sa_by_rep(x[x$I_level == 0.8, ]), by = "rep", suffixes = c("_03", "_08"))
  s3 <- ci(m$SA_03); s8 <- ci(m$SA_08); inc <- ci(m$SA_08 - m$SA_03)
  data.frame(parameter = x$parameter[1], value = x$value[1], n_reps = nrow(m),
             sa_03 = s3[1], sa_03_lo = s3[2], sa_03_hi = s3[3],
             sa_08 = s8[1], sa_08_lo = s8[2], sa_08_hi = s8[3],
             increase = inc[1], increase_lo = inc[2], increase_hi = inc[3])
}))
write.csv(rb, file.path(OUT, "robustness.csv"), row.names = FALSE)

v <- rb[rb$parameter != "focal", ]
print(rb, digits = 2, row.names = FALSE)
cat("\nSA at I = 0.8 above zero:", sum(v$sa_08_lo > 0), "of", nrow(v), "variants\n")
cat("Increase from 0.3 to 0.8 above zero:", sum(v$sa_08_lo > 0 & v$increase_lo > 0), "of", sum(v$sa_08_lo > 0), "\n")
