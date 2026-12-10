# Focal design:  (descriptives), (repeated-measures ANOVAs)
# and super-additivity (SA) of performance, decisiveness and correctness.
# Run from the repository root:  Rscript analysis/analyze_focal.R
# Output in analysis/output/
#
# The replication is the unit of analysis (n = 100). Task interdependence is binned
# into low (0.3, 0.4), medium (0.5, 0.6) and high (0.7, 0.8).
# SA = OxP - O-only - P-only + Neither, computed within replication.

OUT <- "analysis/output"
dir.create(OUT, showWarnings = FALSE)
d <- read.csv("data/focal_results.csv")
d$bin <- cut(d$I_level, c(0, 0.45, 0.65, 1), labels = c("Low", "Medium", "High"))

MEASURES <- c(`Team performance` = "performance", Correctness = "correctness", Decisiveness = "decisiveness",
              `Response alignment` = "response_alignment", `Representation agreement` = "representation_agreement",
              `Representation accuracy` = "representation_accuracy")
CONDITIONS <- c("Neither", "O-only", "P-only", "OxP")
f3 <- function(x) sub("^(-?)0\\.", "\\1.", formatC(x, format = "f", digits = 3))

# Replication-level means per bin
r <- aggregate(d[, MEASURES], by = list(rep = d$rep, condition = d$condition, bin = d$bin), FUN = mean)

# Table 5.2: M (SD) across replications
t2 <- do.call(rbind, lapply(levels(d$bin), function(b) do.call(rbind, lapply(CONDITIONS, function(cn) {
  x <- r[r$bin == b & r$condition == cn, ]
  data.frame(b, cn, t(sapply(MEASURES, function(m) sprintf("%s (%s)", f3(mean(x[[m]])), f3(sd(x[[m]]))))))
}))))
names(t2) <- c("Task interdependence", "Condition", names(MEASURES))
write.csv(t2, file.path(OUT, "Table5.2_descriptives.csv"), row.names = FALSE)

# Table 5.3: O x P x I repeated-measures ANOVA with replication as error stratum
r$O <- factor(r$condition %in% c("O-only", "OxP"))
r$P <- factor(r$condition %in% c("P-only", "OxP"))
r$rep <- factor(r$rep)
rm_anova <- function(dv) {
  s <- summary(aov(as.formula(paste(dv, "~ O * P * bin + Error(rep / (O * P * bin))")), data = r))
  do.call(rbind, lapply(names(s)[-1], function(st) {
    tab <- s[[st]][[1]]; rn <- trimws(rownames(tab)); e <- rn != "Residuals"
    data.frame(effect = sub("bin", "I", rn[e]), df1 = tab$Df[e], df2 = tab$Df[!e],
               F = tab$`F value`[e], p = tab$`Pr(>F)`[e],
               eta_p2 = tab$`Sum Sq`[e] / (tab$`Sum Sq`[e] + tab$`Sum Sq`[!e]))
  }))
}
t3 <- do.call(rbind, lapply(names(MEASURES), function(m) data.frame(measure = m, rm_anova(MEASURES[[m]]))))
write.csv(t3, file.path(OUT, "Table5.3_anova.csv"), row.names = FALSE)

# Super-additivity per replication and interdependence level
sa_by_rep <- function(m) {
  w <- reshape(d[, c("rep", "I_level", "condition", m)], idvar = c("rep", "I_level"),
               timevar = "condition", direction = "wide")
  names(w) <- sub(paste0(m, "."), "", names(w), fixed = TRUE)
  w$SA <- w$OxP - w$`O-only` - w$`P-only` + w$Neither
  w[order(w$rep, w$I_level), c("rep", "I_level", "SA")]
}
test <- function(x, label) {
  tt <- t.test(x)
  data.frame(estimate = mean(x), ci_lo = tt$conf.int[1], ci_hi = tt$conf.int[2],
             t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value, d = mean(x) / sd(x), row.names = label)
}
sa_summary <- function(m) {
  s <- sa_by_rep(m)
  lev <- sort(unique(s$I_level))
  Y <- t(sapply(split(s, s$rep), function(x) x$SA[order(x$I_level)]))  # replications x levels
  bins <- list(Low = 1:2, Medium = 3:4, High = 5:6)
  quad <- poly(lev, 2)[, 2]
  out <- rbind(
    do.call(rbind, lapply(seq_along(lev), function(k) test(Y[, k], paste("I =", lev[k])))),
    do.call(rbind, lapply(names(bins), function(b) test(rowMeans(Y[, bins[[b]]]), b))),
    test(rowMeans(Y), "Overall"),
    test(apply(Y, 1, function(y) coef(lm(y ~ lev))[2]), "Linear trend (slope per unit I)"),
    test(as.vector(Y %*% quad), "Quadratic trend (contrast)"))
  data.frame(measure = m, effect = rownames(out), out, row.names = NULL)
}
sa <- do.call(rbind, lapply(c("performance", "decisiveness", "correctness"), sa_summary))
write.csv(sa, file.path(OUT, "superadditivity.csv"), row.names = FALSE)

print(t2, row.names = FALSE)
print(transform(t3, F = round(F, 2), p = signif(p, 3), eta_p2 = round(eta_p2, 3)), row.names = FALSE)
print(transform(sa, estimate = round(estimate, 4), ci_lo = round(ci_lo, 4), ci_hi = round(ci_hi, 4),
                t = round(t, 2), p = signif(p, 3), d = round(d, 2)), row.names = FALSE)
