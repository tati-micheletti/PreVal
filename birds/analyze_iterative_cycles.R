# NEW analysis script (2026-12-11) for amendment 46 of ANALYSIS_PLAN_BIRDS.md (iterative cycles; forecast matrix).
# Reads the EXISTING refit-arm results (run_refit/analysis/allModels.csv); trains nothing. Predictions P-I1..P-I5 were written into the plan BEFORE this script was run.
# Unit = target year. Loss = column `realized` (calibrated test loss on the shared test cases). PreVal-refit = FutureUnseenRefit; status quo = FutureTaintedRefit.
root <- file.path("..","outputs","birds_v4","results","v4")
out  <- file.path("..","outputs","birds_v4","iterative"); dir.create(out, showWarnings = FALSE)
sp <- c(Chloris_chloris = "Greenfinch", Dendrocopos_major = "Great spotted woodpecker")
REG <- c(FutureUnseenRefit = "PreVal-refit", FutureTaintedRefit = "Status-quo-refit")
signflip <- function(x) { x <- x[is.finite(x)]; n <- length(x); s <- as.matrix(expand.grid(rep(list(c(-1, 1)), n)))
  m <- as.vector(s %*% x) / n; mean(abs(m) >= abs(mean(x)) - 1e-12) }
ktau <- function(h, l) if (length(l) >= 4) { r <- suppressWarnings(cor.test(h, l, method = "kendall")); c(tau = unname(r$estimate), p = r$p.value) } else c(tau = NA, p = NA)
slope <- function(h, l) if (length(l) >= 3) unname(coef(lm(l ~ h))[2]) else NA_real_
res <- list(); mat <- list(); upd <- list(); fix <- list(); dif <- list()
for (s in names(sp)) {
  x <- read.csv(file.path(root, s, "run_refit", "analysis", "allModels.csv"))
  x <- x[x$typeValidation %in% names(REG), ]
  x$reg <- REG[x$typeValidation]; x$lvl <- x$numberOfCovariates
  x <- aggregate(realized ~ reg + lvl + windowStart + historyEnd + testYear, data = x, FUN = mean)   # mean over replicates, if any
  x$lead <- x$testYear - x$historyEnd; x$h <- x$historyEnd
  for (lv in sort(unique(x$lvl))) for (r in REG) {
    e <- x[x$lvl == lv & x$reg == r & x$windowStart == 2005, ]                # expanding window
    ro <- x[x$lvl == lv & x$reg == r & x$windowStart == x$historyEnd - 5, ]   # rolling window of fixed length (6 years)
    L <- function(d, h, Y) { v <- d$realized[d$h == h & d$testYear == Y]; if (length(v) == 1) v else NA_real_ }
    Ys <- 2012:2024
    D  <- sapply(Ys, function(Y) L(e, 2010, Y)  - L(e,  Y - 1, Y))                    # path gain, expanding
    Dr <- sapply(Ys, function(Y) L(e, 2010, Y)  - L(ro, Y - 1, Y))                    # path gain with a rolling last forecast
    upd[[length(upd) + 1]] <- data.frame(species = s, level = lv, regime = r, targetYear = Ys, pathGain = D, pathGainRolling = Dr,
                                         first = sapply(Ys, function(Y) L(e, 2010, Y)), last = sapply(Ys, function(Y) L(e, Y - 1, Y)))
    res[[length(res) + 1]] <- data.frame(species = s, level = lv, regime = r, n = sum(is.finite(D)), meanGain = mean(D, na.rm = TRUE), nPositive = sum(D > 0, na.rm = TRUE),
                                         pSignFlip = signflip(D), meanGainRolling = mean(Dr, na.rm = TRUE), nPositiveRolling = sum(Dr > 0, na.rm = TRUE))
    for (l in c(1, 2, 3, 5)) {                                                      # cycle effect at fixed lead
      for (w in c("expanding", "rolling")) { d <- if (w == "expanding") e else ro; d <- d[d$lead == l, ]; d <- d[order(d$h), ]
        k <- ktau(d$h, d$realized); fix[[length(fix) + 1]] <- data.frame(species = s, level = lv, regime = r, window = w, lead = l, n = nrow(d), slopePerCycle = slope(d$h, d$realized), tau = k["tau"], pKendall = k["p"]) } }
    mat[[length(mat) + 1]] <- cbind(species = s, level = lv, regime = r, e[, c("h", "testYear", "lead", "realized")])
  }
  # PreVal-refit minus status-quo-refit, per target year at first and last forecast of each path, and slope over cycles at fixed lead
  for (lv in sort(unique(x$lvl))) {
    e <- x[x$lvl == lv & x$windowStart == 2005, ]
    pv <- e[e$reg == "PreVal-refit", ]; sq <- e[e$reg == "Status-quo-refit", ]; m <- merge(pv, sq, by = c("h", "testYear", "lead"), suffixes = c(".pv", ".sq")); m$diff <- m$realized.pv - m$realized.sq
    first <- sapply(2012:2024, function(Y) m$diff[m$h == 2010 & m$testYear == Y]); last <- sapply(2012:2024, function(Y) m$diff[m$h == Y - 1 & m$testYear == Y])
    dif[[length(dif) + 1]] <- data.frame(species = s, level = lv, what = c("first forecast (long lead)", "last forecast (lead 1)"), n = 13,
      mean = c(mean(first), mean(last)), nNegative = c(sum(first < 0), sum(last < 0)), pSignFlip = c(signflip(first), signflip(last)))
    for (l in c(1, 3)) { d <- m[m$lead == l, ]; d <- d[order(d$h), ]; k <- ktau(d$h, d$diff)
      dif[[length(dif) + 1]] <- data.frame(species = s, level = lv, what = paste0("difference slope per cycle, lead ", l), n = nrow(d), mean = slope(d$h, d$diff), nNegative = sum(d$diff < 0), pSignFlip = k["p"]) }
  }
}
bind <- function(l) do.call(rbind, l)
R <- bind(res); U <- bind(upd); FX <- bind(fix); DF <- bind(dif); M <- bind(mat)
write.csv(R, file.path(out, "path_gain_summary.csv"), row.names = FALSE); write.csv(U, file.path(out, "path_gain_by_target_year.csv"), row.names = FALSE)
write.csv(FX, file.path(out, "cycle_effect_fixed_lead.csv"), row.names = FALSE); write.csv(DF, file.path(out, "preval_minus_statusquo.csv"), row.names = FALSE); write.csv(M, file.path(out, "forecast_matrix.csv"), row.names = FALSE)
# ---- figure: forecast paths (level 10): x = cycle (year of the last data), y = realised loss on the target year, one line per target year
pdf(file.path(out, "forecast_paths_level10.pdf"), width = 9, height = 7); par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), las = 1)
pal <- colorRampPalette(c("#cfd8e6", "#1f3b6e"))(13)
for (s in names(sp)) for (r in REG) {
  d <- M[M$species == s & M$level == 10 & M$regime == r, ]; plot(NA, xlim = c(2010, 2023), ylim = range(d$realized), xlab = "Last year of data in the model", ylab = "Realised loss on the target year", main = paste(sp[s], "-", r), bty = "l")
  for (Y in 2012:2024) { z <- d[d$testYear == Y, ]; z <- z[order(z$h), ]; lines(z$h, z$realized, col = pal[Y - 2011], lwd = 1.4); points(z$h, z$realized, col = pal[Y - 2011], pch = 19, cex = .5) } }
dev.off()
options(width = 220, digits = 3)
cat("\n== P-I1: path gain D(Y) = L(first forecast) - L(last forecast); 13 target years (2012-2024)\n"); print(R[R$level == 10, ], row.names = FALSE); print(R[R$level != 10, ], row.names = FALSE)
cat("\n== P-I2 / P-I3: PreVal-refit minus status-quo-refit\n"); print(DF[DF$level == 10, ], row.names = FALSE)
cat("\n== P-I3 / P-I4: cycle effect at fixed lead (level 10)\n"); print(FX[FX$level == 10 & FX$lead %in% c(1, 3), ], row.names = FALSE)
