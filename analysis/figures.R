# Figures 5.3, 5.4 and E1. Run analyze_robustness.R first.
# Run from the repository root:  Rscript analysis/figures.R
# Output in figures/ (600 dpi, 6.5 in wide). Figures 5.1 and 5.2 are not produced by code.

FONT <- if (.Platform$OS.type == "windows") {
  windowsFonts(TNR = windowsFont("Times New Roman")); "TNR"
} else if (Sys.info()[["sysname"]] == "Darwin") "Times New Roman" else "Liberation Serif"
OUT <- "figures"
dir.create(OUT, showWarnings = FALSE)
CONDITIONS <- c("Neither", "O-only", "P-only", "OxP")
FILL <- c(Neither = "white", `O-only` = "grey75", `P-only` = "grey45", OxP = "black")

open_png <- function(name, w, h) {
  png(file.path(OUT, name), width = w, height = h, units = "in", res = 600, family = FONT,
      type = if (.Platform$OS.type == "windows") "windows" else "cairo")
  par(ps = 10, las = 1, tcl = -0.3, mgp = c(2.4, 0.6, 0), bty = "l", lwd = 0.8)
}
ci_t <- function(x) { m <- mean(x); h <- qt(.975, length(x) - 1) * sd(x) / sqrt(length(x)); c(m, m - h, m + h) }
f3 <- function(x) formatC(x, format = "f", digits = 3)
f2 <- function(x) sub("^(-?)0\\.", "\\1.", formatC(x, format = "f", digits = 2))

d <- read.csv("data/focal_results.csv")
d$bin <- factor(cut(d$I_level, c(0, 0.45, 0.65, 1), labels = c("Low", "Medium", "High")))

# Figure 5.3: team performance by condition and interdependence (replication-level means, SE)
r <- aggregate(performance ~ rep + bin + condition, data = d, FUN = mean)
M  <- sapply(levels(d$bin), function(b) tapply(r$performance[r$bin == b], r$condition[r$bin == b], mean)[CONDITIONS])
SE <- sapply(levels(d$bin), function(b) tapply(r$performance[r$bin == b], r$condition[r$bin == b],
                                               function(x) sd(x) / sqrt(length(x)))[CONDITIONS])
open_png("Figure5.3_condition_means.png", 6.5, 4)
par(mar = c(3.6, 4.2, 0.8, 0.5))
bp <- barplot(M, beside = TRUE, col = FILL[CONDITIONS], border = "black", lwd = 0.6, ylim = c(0, 0.22),
              axes = FALSE, names.arg = rep("", 3), space = c(0, 0.8))
axis(2, at = seq(0, 0.20, 0.05), labels = f2(seq(0, 0.20, 0.05)), lwd = 0.8)
axis(1, at = colMeans(bp), labels = levels(d$bin), tick = FALSE, line = -0.6)
mtext("Task interdependence", side = 1, line = 2.2)
mtext("Team performance", side = 2, line = 3.0, las = 0)
arrows(bp, M - SE, bp, M + SE, angle = 90, code = 3, length = 0.02, lwd = 0.7)
bench <- M["O-only", ] + M["P-only", ] - M["Neither", ]
segments(bp[4, ] - 0.62, bench, bp[4, ] + 0.62, bench, col = "grey60", lwd = 2.4, lend = "butt")
leg <- legend("topright", legend = c(CONDITIONS, "Additive benchmark"), fill = c(FILL[CONDITIONS], NA),
              border = c(rep("black", 4), NA), bty = "n", cex = 0.9, y.intersp = 1.1, x.intersp = 0.6)
bx <- leg$rect$left + c(1.2, 2.25) * strwidth("M", cex = 0.9)
segments(bx[1], leg$text$y[5], bx[2], leg$text$y[5], col = "grey60", lwd = 2.4, lend = "butt")
dev.off()

# Figure 5.4: super-additivity of performance, decisiveness and correctness by interdependence (95% CI)
sa_by_rep <- function(m) {
  w <- reshape(d[, c("rep", "I_level", "condition", m)], idvar = c("rep", "I_level"),
               timevar = "condition", direction = "wide")
  names(w) <- sub(paste0(m, "."), "", names(w), fixed = TRUE)
  w$SA <- w$OxP - w$`O-only` - w$`P-only` + w$Neither
  w
}
lev <- sort(unique(d$I_level))
VARS <- c(performance = "Team performance", decisiveness = "Decisiveness", correctness = "Correctness")
LTY <- c(performance = 1, decisiveness = 2, correctness = 3)
PCH <- c(performance = 16, decisiveness = 2, correctness = 0)
OFF <- c(performance = 0, decisiveness = -0.012, correctness = 0.012)
S <- lapply(setNames(names(VARS), names(VARS)), function(v) {
  w <- sa_by_rep(v); t(sapply(lev, function(I) ci_t(w$SA[w$I_level == I])))
})
yr <- range(unlist(lapply(S, function(s) s[, 2:3])), 0)
open_png("Figure5.4_superadditivity.png", 6.5, 4)
par(mar = c(3.6, 4.6, 0.8, 0.5))
plot(NA, xlim = c(0.27, 0.83), ylim = yr, axes = FALSE, xlab = "", ylab = "")
axis(1, at = lev, labels = formatC(lev, format = "f", digits = 1), lwd = 0.8)
yt <- pretty(yr, 6); axis(2, at = yt, labels = f2(yt), lwd = 0.8)
mtext("Task interdependence", side = 1, line = 2.2)
mtext("Deviation from additive benchmark", side = 2, line = 3.4, las = 0)
abline(h = 0, col = "grey50", lwd = 0.8)
for (k in names(VARS)) {
  s <- S[[k]]; x <- lev + OFF[k]
  arrows(x, s[, 2], x, s[, 3], angle = 90, code = 3, length = 0.02, lwd = 0.7)
  lines(x, s[, 1], lty = LTY[k], lwd = 1.2); points(x, s[, 1], pch = PCH[k], cex = 0.9, bg = "white")
}
legend(x = 0.34, y = yr[2], legend = VARS, lty = LTY, pch = PCH, lwd = 1.2, bty = "n", cex = 0.9,
       y.intersp = 1.3, seg.len = 3, x.intersp = 1)
dev.off()

# Figure E1: robustness of super-additivity
rb <- read.csv("analysis/output/robustness.csv", colClasses = c(value = "character"))
NAMES <- c(softmax_temperature = "Softmax temperature", observation_prob = "Observation probability",
           observation_error = "Observation error", decode_fidelity = "Transmission fidelity",
           generalist_weight = "Weight outside expertise", alpha = "Weight on observations",
           n_types = "Number of situation types", drift_rate = "Drift rate",
           drift_n_flip = "Features changed per drift", shared_libraries = "Identical libraries")
foc <- rb[rb$parameter == "focal", ]
rb <- rb[rb$parameter != "focal", ]
rb <- rb[order(match(rb$parameter, names(NAMES)), suppressWarnings(as.numeric(rb$value))), ]
lab <- ifelse(rb$parameter == "shared_libraries", NAMES[rb$parameter],
              paste0(NAMES[rb$parameter], " = ", sub("^0\\.", ".", rb$value)))
lab <- c("Focal model", lab)
tab <- rbind(foc, rb); n <- nrow(tab); yy <- n:1
panel <- function(m, lo, hi, xl, labels) {
  xr <- range(c(0, lo, hi))
  plot(NA, xlim = xr, ylim = c(0.5, n + 0.5), axes = FALSE, xlab = "", ylab = "")
  abline(v = 0, col = "grey50", lwd = 0.8)
  segments(lo, yy, hi, yy, lwd = 0.8)
  points(m, yy, pch = ifelse(lo > 0, 16, 1), cex = 0.9, bg = "white")
  xt <- pretty(xr, 4)
  axis(1, at = xt, labels = sub("^(-?)0\\.", "\\1.", f3(xt)), lwd = 0.8, cex.axis = 0.8, padj = -0.2, gap.axis = 0)
  if (labels) {
    axis(2, at = yy[-1], labels = lab[-1], lwd = 0, cex.axis = 0.85)
    axis(2, at = yy[1], labels = lab[1], lwd = 0, cex.axis = 0.85, font = 2)
  }
  mtext(xl, side = 1, line = 2.3, cex = 0.9)
}
open_png("FigureE1_robustness.png", 6.5, 6.6)
layout(matrix(1:2, 1), widths = c(1.55, 1))
par(mar = c(3.8, 12.5, 0.8, 0.6))
panel(tab$sa_08, tab$sa_08_lo, tab$sa_08_hi, "Super-additivity at task interdependence 0.8", TRUE)
par(mar = c(3.8, 0.6, 0.8, 0.8))
panel(tab$increase, tab$increase_lo, tab$increase_hi, "Increase from 0.3 to 0.8", FALSE)
dev.off()
