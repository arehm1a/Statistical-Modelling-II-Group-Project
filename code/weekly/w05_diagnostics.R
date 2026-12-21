# =============================================================================
# w05_diagnostics.R - Data Brief week 5: return to the injury model and check it.
# Week 4 notes: for UNGROUPED binary data the deviance and ordinary residual plots
# are uninformative, so use grouped checks and binned residuals (Week 5 practical).
# =============================================================================
source("code/00_setup.R")
library(arm)
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players
m <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = p)

# ---- 1. Why the usual checks fail here ---------------------------------------------
c(deviance = deviance(m), df = df.residual(m))   # NOT chi-squared for 0/1 data
save_png("weekly/w05_raw_vs_binned_residuals", {
  par(mfrow = c(1, 2))
  plot(fitted(m), residuals(m, type = "pearson"), xlab = "Fitted probability",
       ylab = "Pearson residual", main = "Raw residuals: two curves")
  binnedplot(fitted(m), residuals(m, type = "response"), main = "Binned residuals")
})

# ---- 2. Grouped goodness of fit (Hosmer-Lemeshow style, 10 groups) --------------------
f <- fitted(m); bins <- cut(f, quantile(f, 0:10 / 10), include.lowest = TRUE)
obs <- tapply(p$injured, bins, sum); exp_ <- tapply(f, bins, sum); nb <- as.vector(table(bins))
HL <- sum((obs - exp_)^2 / (exp_ * (1 - exp_ / nb)))
c(HL = HL, df = 8, p_value = pchisq(HL, 8, lower.tail = FALSE))

# ---- 3. Is something missing? Binned residuals against each covariate -------------------
save_png("weekly/w05_binned_by_covariate", {
  par(mfrow = c(1, 3))
  binnedplot(p$age, residuals(m, type = "response"), xlab = "Age", main = "vs age")
  binnedplot(p$training_load, residuals(m, type = "response"), nclass = 5,
             xlab = "Training load", main = "vs training load")
  binnedplot(p$minutes_played, residuals(m, type = "response"), xlab = "Minutes",
             main = "vs minutes")
})
# Look at the injury rate by age band x load band: does the load effect change with age?
with(p, round(tapply(injured, list(cut(age, c(16, 22, 26, 30, 37)),
                                   cut(training_load, c(0, 2, 3, 5))), mean), 2))
m_int <- update(m, . ~ . + age:training_load)
anova(m, m_int, test = "Chisq")                   # interaction suggested by the diagnostics

# ---- 4. Leverage and influence ------------------------------------------------------------
n <- nrow(p); k <- length(coef(m_int))
c(mean_leverage = mean(hatvalues(m_int)), p_over_n = k / n)
sum(hatvalues(m_int) > 2 * k / n)                 # high-leverage players
head(sort(cooks.distance(m_int), decreasing = TRUE))
save_png("weekly/w05_influence", {
  par(mfrow = c(1, 2))
  plot(hatvalues(m_int), rstandard(m_int), xlab = "Leverage", ylab = "Std. deviance residual",
       main = "Residuals vs leverage"); abline(v = 2 * k / n, lty = 2)
  plot(cooks.distance(m_int), type = "h", ylab = "Cook's distance", main = "Cook's distance")
})
