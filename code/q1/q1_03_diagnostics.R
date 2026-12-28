# =============================================================================
# q1_03_diagnostics.R - Q1 goodness of fit and diagnostics    OWNER: Ian (B)
# Goal: show the final model fits adequately and no player drives the results.
# Note: for UNGROUPED binary data the residual deviance is NOT chi-squared,
#       so use grouped checks (Hosmer-Lemeshow, calibration) instead.
# =============================================================================
source("code/q1/q1_00_model_spec.R")
m_gk <- fit_q1(f_gk_sens)

# ---- Goodness of fit ---------------------------------------------------------
rbind(final = hl_test(m_final), gk_sensitivity = hl_test(m_gk))   # 10 groups
# robustness to grouping
sapply(c(5, 8, 12), function(g) hl_test(m_final, g = g)["p"])
c(AUC_final = auc(m_final), AUC_gk = auc(m_gk))                    # discrimination

# ---- Calibration plot (observed vs fitted by decile) -------------------------
cal <- function(fit) {
  f <- fitted(fit); b <- cut(f, quantile(f, 0:10 / 10), include.lowest = TRUE)
  data.frame(fitted = tapply(f, b, mean), observed = tapply(fit$y, b, mean),
             n = as.vector(table(b)))
}
cal_final <- cal(m_final)
cal_final$se <- sqrt(cal_final$observed * (1 - cal_final$observed) / cal_final$n)

# ---- Residuals and influence -------------------------------------------------
infl <- data.frame(q1[, c("team", "position", "age", "training_load",
                          "prev_injuries", "injured")],
                   fitted = fitted(m_final), lev = hatvalues(m_final),
                   cook = cooks.distance(m_final), rstd = rstandard(m_final))
head(infl[order(-infl$cook), ], 5)                        # most influential players
# Refit without the 5 most influential: do conclusions change?
drop5 <- order(-infl$cook)[1:5]
m_drop5 <- update(m_final, data = q1[-drop5, ])
round(cbind(all = coef(m_final), without_top5 = coef(m_drop5)), 3)

# Binned residuals vs age (checks the age functional form)
age_bins <- cut(q1$age, quantile(q1$age, 0:8 / 8), include.lowest = TRUE)
br <- tapply(residuals(m_final, type = "response"), age_bins, mean)
round(br, 3)

save_png("q1/diagnostics", {
  par(mfrow = c(1, 2))
  plot(cal_final$fitted, cal_final$observed, pch = 16,
       xlim = c(0, 0.6), ylim = c(0, 0.6), xlab = "Mean fitted probability",
       ylab = "Observed proportion", main = "(a) Calibration")
  arrows(cal_final$fitted, pmax(0, cal_final$observed - 1.96 * cal_final$se),
         cal_final$fitted, cal_final$observed + 1.96 * cal_final$se,
         angle = 90, code = 3, length = 0.03)
  abline(0, 1, lty = 2)
  plot(infl$lev, infl$cook, xlab = "Leverage", ylab = "Cook's distance",
       main = "(b) Influence")
})

# ---- Binned residual plots (Week 5 practical, arm::binnedplot) ---------------
# For 0/1 data, raw residual plots show two curves and the residual deviance is
# not a GOF test (Week 4 notes). Binned residuals average the residuals within bins
# of the fitted value (or a covariate); about 95% should fall inside the +/- 2 SE
# bands.
library(arm)
res_resp <- residuals(m_final, type = "response")
save_png("q1/binned_residuals", {
  par(mfrow = c(1, 3))
  binnedplot(fitted(m_final), res_resp, main = "(a) vs fitted probability")
  binnedplot(q1$age, res_resp, xlab = "Age", main = "(b) vs age")
  binnedplot(q1$training_load, res_resp, nclass = 5, xlab = "Training load",
             main = "(c) vs load")
}, width = 1500, height = 500)
# Same plot for the GK-sensitivity model, to compare with (a)
save_png("q1/binned_residuals_gk_sensitivity", {
  binnedplot(fitted(m_gk), residuals(m_gk, type = "response"),
             main = "GK x age sensitivity model")
})

# ---- Conclusion --------------------------------------------------------------
# The Hosmer-Lemeshow test rejects the final model with 10 groups (23.6 on 8 df,
# p = 0.003) but not with 5, 8 or 12, so the evidence of poor fit depends on the
# grouping. Adding goalkeeper by age removes the rejection (p = 0.22, 10 groups).
# We report that term as a sensitivity check and do not add it: it is one of nine
# extra terms tested in q1_02, and only 12 of 62 goalkeepers are older than 27.
