# ==============================================================================
# PURE BASE-R PUBLICATION FIGURE GENERATOR (WORKS IN BOTH RGUI & RSTUDIO!)
#
# FIXES INCLUDED:
#   1. Displays all plots LIVE ON SCREEN in RGui / RStudio immediately!
#   2. Never crashes with 'Permission denied' when RGui's working directory is
#      C:\Program Files\R\... — saves PNG copies safely to ~/Documents/GLM_R_Plots
#      (or tempdir() if Documents is unavailable).
#   3. 100% pure Base R graphics — zero external packages needed.
# ==============================================================================

C_ETA <- "#0072B2"
C_MU  <- "#D55E00"
C_VAR <- "#009E73"
C_LAT <- "#CC79A7"

draw_fig1_ols <- function() {
  par(mfrow = c(1, 1), mar = c(4.5, 4.5, 3.2, 1.5))
  df2  <- data.frame(x = 1:5, y = c(2, 4, 5, 4, 5))
  fit2 <- lm(y ~ x, data = df2)
  xg   <- seq(1, 5, length.out = 200)
  ci   <- predict(fit2, newdata = data.frame(x = xg), interval = "confidence")
  pi   <- predict(fit2, newdata = data.frame(x = xg), interval = "prediction")

  plot(df2$x, df2$y, xlim = c(1, 5), ylim = c(0, 8), pch = 19, cex = 1.4,
       xlab = "Training hours (x)", ylab = "Performance score (y)",
       main = "Sec 2-3: OLS Fit, 95% Mean CI vs. 95% Prediction Interval")
  polygon(c(xg, rev(xg)), c(pi[, "lwr"], rev(pi[, "upr"])), col = adjustcolor(C_VAR, 0.15), border = NA)
  polygon(c(xg, rev(xg)), c(ci[, "lwr"], rev(ci[, "upr"])), col = adjustcolor(C_ETA, 0.25), border = NA)
  lines(xg, ci[, "fit"], col = C_MU, lwd = 3)
  lines(xg, pi[, "lwr"], col = C_VAR, lty = 2, lwd = 1.8)
  lines(xg, pi[, "upr"], col = C_VAR, lty = 2, lwd = 1.8)
  points(df2$x, df2$y, pch = 19, cex = 1.4)
  legend("topleft",
         legend = c("Fitted Mean (2.2 + 0.6x)", "95% Mean CI (sqrt(h0))", "95% Prediction PI (sqrt(1 + h0))"),
         col = c(C_MU, C_ETA, C_VAR), lwd = c(3, 8, 2), lty = c(1, 1, 2), bty = "n")
}

draw_fig2_core_glms <- function() {
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.2, 1.2))
  age <- seq(0, 60, length.out = 300)
  eta <- -4 + 0.08 * age
  plot(age, plogis(eta), type = "l", lwd = 3, col = C_MU, ylim = c(0, 1),
       xlab = "Structure age a (years)", ylab = "Failure probability pi(a)",
       main = "Sec 6: logit(pi) = -4 + 0.08a")
  lines(age, pnorm(eta / 1.7), col = C_ETA, lwd = 2, lty = 2)
  lines(age, 1 - exp(-exp(eta - 0.35)), col = C_LAT, lwd = 2, lty = 3)
  points(c(20, 30), plogis(-4 + 0.08 * c(20, 30)), pch = 19, col = C_MU, cex = 1.3)
  legend("topleft", legend = c("Logit", "Probit (scaled)", "Cloglog"),
         col = c(C_MU, C_ETA, C_LAT), lwd = c(3, 2, 2), lty = c(1, 2, 3), bty = "n")

  yc   <- seq(0.1, 50, length.out = 400)
  mu_g <- exp(2.8)
  plot(yc, dgamma(yc, shape = 4, scale = 0.25 * mu_g), type = "l", lwd = 3, col = C_MU,
       xlab = "Repair cost Y (thousands of EGP)", ylab = "Density f(y | x)",
       main = "Sec 8: Gamma (16.45k) vs. Lognormal (18.63k)")
  lines(yc, dlnorm(yc, meanlog = 2.8, sdlog = 0.5), col = C_VAR, lwd = 2.5, lty = 2)
  abline(v = mu_g, col = C_MU, lwd = 2)
  abline(v = exp(2.8 + 0.125), col = C_VAR, lwd = 2, lty = 3)
  legend("topright", legend = c("Gamma Mean = 16.45k", "Lognormal Mean = 18.63k"),
         col = c(C_MU, C_VAR), lwd = c(3, 2.5), lty = c(1, 2), bty = "n")
}

draw_fig3_extensions <- function() {
  par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.2, 1.2))
  k_vals   <- 0:18
  pmf_pois <- dpois(k_vals, lambda = 4)
  pmf_nb   <- dnbinom(k_vals, size = 2, mu = 4)
  plot(k_vals - 0.12, pmf_pois, type = "h", lwd = 5, col = C_ETA, ylim = c(0, 0.22),
       xlab = "Count k", ylab = "Probability P(Y = k)",
       main = "Sec 13: Poisson(Var=4) vs. NB(Var=12)")
  lines(k_vals + 0.12, pmf_nb, type = "h", lwd = 5, col = C_MU)
  legend("topright", legend = c("Poisson (Var = 4)", "NB (alpha=0.5, Var = 12)"),
         col = c(C_ETA, C_MU), lwd = 5, bty = "n")

  load_x <- seq(0, 5, length.out = 200)
  plot(load_x, plogis(-2 + 0.8 * load_x), type = "l", lwd = 3, col = C_MU, ylim = c(0, 1),
       xlab = "Load index x", ylab = "Failure probability",
       main = "Sec 14: Conditional Sites vs. Marginal GEE")
  lines(load_x, plogis(-2 + 0.8 * load_x - 1.5), col = C_ETA, lwd = 2)
  lines(load_x, plogis(-2 + 0.8 * load_x + 1.5), col = C_VAR, lwd = 2)
  z_grid <- seq(-4, 4, length.out = 81)
  w_grid <- dnorm(z_grid) / sum(dnorm(z_grid))
  marg_p <- sapply(load_x, function(lx) sum(w_grid * plogis(-2 + 0.8 * lx + 1.5 * z_grid)))
  lines(load_x, marg_p, col = C_LAT, lwd = 3.5, lty = 2)
  legend("topleft", legend = c("Site B (b=0)", "Sites A/C (b=+-1.5)", "Marginal E_b[pi]"),
         col = c(C_MU, C_ETA, C_LAT), lwd = c(3, 2, 3.5), lty = c(1, 1, 2), bty = "n")
}

# 1. Draw live to screen in RGui / RStudio!
if (interactive()) {
  draw_fig1_ols()
  if (.Platform$OS.type == "windows") dev.new()
  draw_fig2_core_glms()
  if (.Platform$OS.type == "windows") dev.new()
  draw_fig3_extensions()
  par(mfrow = c(1, 1))
}

# 2. Also save PNG copies safely into a guaranteed writable user directory
tryCatch({
  docs_dir <- file.path(path.expand("~"), "GLM_R_Plots")
  if (!dir.exists(docs_dir)) dir.create(docs_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(docs_dir)) docs_dir <- file.path(tempdir(), "GLM_R_Plots")
  if (!dir.exists(docs_dir)) dir.create(docs_dir, recursive = TRUE, showWarnings = FALSE)

  png(file.path(docs_dir, "R_Fig1_OLS_CI_vs_PI.png"), width = 1600, height = 900, res = 180)
  draw_fig1_ols(); dev.off()

  png(file.path(docs_dir, "R_Fig2_Logistic_and_Gamma_Cost.png"), width = 2200, height = 950, res = 180)
  draw_fig2_core_glms(); dev.off()

  png(file.path(docs_dir, "R_Fig3_NB_and_GLMM_Attenuation.png"), width = 2200, height = 950, res = 180)
  draw_fig3_extensions(); dev.off()

  cat("\nPlots displayed on screen AND saved as PNGs in:\n  ", normalizePath(docs_dir, mustWork = FALSE), "\n")
}, error = function(e) {
  cat("\nPlots displayed on screen! (Note on PNG export:", conditionMessage(e), ")\n")
})
