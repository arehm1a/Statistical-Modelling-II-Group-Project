# =============================================================================
# w04_week4_interactions_and_fit.R - Q1, week 4 method            OWNER: Ian (B)
# Week 4: interactions, goodness of fit and diagnostics (Data Brief lab week 5).
# Purpose: answer the second half of Q1 - does the association between training
# load and injury depend on age? - then check the final model and interpret it.
# =============================================================================
source("code/ian_q1/w00_setup.R")

main <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = q1)

# ---- 1. Candidate two-way interactions ----------------------------------------------
candidates <- c("age:training_load", "age:prev_injuries", "training_load:prev_injuries")
int_tests <- t(sapply(candidates, function(term) {
  bigger <- update(main, as.formula(paste(". ~ . +", term)))
  c(lrt(main, bigger), AIC = AIC(bigger))
}))
print(round(int_tests, 4))
cat("AIC of main-effects model:", round(AIC(main), 2), "\n")

# ---- 2. Final model ---------------------------------------------------------------
# Principle of hierarchy: age and training_load stay as main effects because
# their interaction is in the model.
final <- m_final_raw            # injured ~ age * training_load + prev_injuries
print(summary(final))
print(anova(final, test = "Chisq"))    # sequential analysis of deviance

# ---- 3. Goodness of fit ------------------------------------------------------------
# The residual deviance is NOT a valid GOF test for ungrouped binary data
# (week 4 notes), so use grouped checks instead.
cat("Residual deviance:", round(deviance(final), 2), "on", df.residual(final),
    "df (not interpretable as a GOF test for binary data)\n")
print(hl_table(final, g = 10))

# The HL result depends on the number of groups, a known weakness of the test,
# so report it across several choices of g
hl_by_g <- t(sapply(c(8, 10, 12, 15), function(g) c(g = g, hl_test(final, g = g))))
print(round(hl_by_g, 3))

# Where is the misfit? The lowest-risk decile has more injuries than expected.
# No single group of players clearly explains this: players aged 22 or under on
# load 4-5 are 27 of its 63 players (4 of its 9 injuries), and goalkeepers are 6
# (1 injury). Report the misfit as sensitive to the grouping (see hl_by_g above).
p_hat <- fitted(final)
low <- q1[p_hat <= quantile(p_hat, 0.1), ]
cat("Lowest-risk decile: observed", sum(low$injured), "injuries, expected",
    round(sum(p_hat[p_hat <= quantile(p_hat, 0.1)]), 2), "\n")
print(table(training_load = low$training_load))
print(summary(low$age))
low_groups <- list(young_high_load = low$age <= 22 & low$training_load >= 4,
                   goalkeepers     = low$gk == 1)
print(sapply(low_groups, function(k) c(players = sum(k), injured = sum(low$injured[k]))))

# Check the load association separately in younger and older players
for (grp in c("under23", "23plus")) {
  d <- if (grp == "under23") q1[q1$age < 23, ] else q1[q1$age >= 23, ]
  m <- glm(injured ~ training_load + prev_injuries, family = binomial, data = d)
  cat("\nLoad OR,", grp, "(n =", nrow(d), "):", round(exp(coef(m)["training_load"]), 2),
      " 95% CI:", round(exp(confint.default(m)["training_load", ]), 2), "\n")
}
# Conclusion: no clear load association in under-23s (CI includes 1), a clear
# positive association in players 23+. Report the load association in younger
# players as UNCERTAIN: both this estimate and the model's ORs at the youngest
# ages are below 1, but the evidence is weak. Do not call high load protective.

br <- binned_residuals(final, n_bins = 20)
cat("Bins outside +/- 2 SE:", sum(abs(br$mean_resid) > br$se2), "of", nrow(br), "\n")
cat("AUC:", round(auc(final), 3), "\n")

# ---- 4. Diagnostics: residuals, leverage, influence --------------------------------
p <- length(coef(final)); n <- nrow(q1)
h <- hatvalues(final); cd <- cooks.distance(final); rs <- rstandard(final)
cat("Leverage > 2p/n:", sum(h > 2 * p / n),
    "| Cook's D > 8/(n-2p):", sum(cd > 8 / (n - 2 * p)),
    "| |std dev resid| > 3:", sum(abs(rs) > 3), "\n")
print(q1[order(-cd)[1:5], c("team", "position", "age", "training_load",
                            "prev_injuries", "injured")])

save_wk("w04_diagnostics", {
  par(mfrow = c(2, 2))
  plot(br$mean_fitted, br$mean_resid, pch = 19,
       ylim = range(c(br$se2, -br$se2, br$mean_resid)),
       xlab = "Mean fitted probability (bin)", ylab = "Mean residual", main = "Binned residuals")
  lines(br$mean_fitted, br$se2, lty = 2); lines(br$mean_fitted, -br$se2, lty = 2)
  abline(h = 0, col = "grey50")
  plot(fitted(final), rs, xlab = "Fitted probability",
       ylab = "Standardised deviance residual", main = "Residuals vs fitted (raw)")
  plot(h, xlab = "Observation", ylab = "Leverage", main = "Leverage")
  abline(h = 2 * p / n, lty = 2)
  plot(cd, type = "h", xlab = "Observation", ylab = "Cook's distance", main = "Cook's distance")
  abline(h = 8 / (n - 2 * p), lty = 2)
})

# Sensitivity: refit without the five most influential players
sens <- update(final, data = q1[-order(-cd)[1:5], ])
print(round(cbind(all = coef(final), without_top5 = coef(sens)), 4))

# ---- 5. Interpretation with uncertainty ----------------------------------------------
b <- coef(final)

# (a) Odds ratio per extra training-load point at a given age:
#     log OR = b_load + b_int * age  (the spec's or_lincomb() gives the CI)
or_ages <- t(sapply(c(18, 20, 23, 25, 28, 30, 33), function(a) {
  L <- setNames(rep(0, length(b)), names(b))
  L[c("training_load", "age:training_load")] <- c(1, a)
  c(age = a, or_lincomb(final, L))
}))
colnames(or_ages) <- c("age", "OR_per_load_point", "lower95", "upper95")
print(round(or_ages, 2))
write.csv(round(or_ages, 3), file.path(wk_out, "w04_load_or_by_age.csv"), row.names = FALSE)

# At which ages does the 95% CI include 1? (Every whole year from 17 to 36)
or_all <- t(sapply(17:36, function(a) {
  L <- setNames(rep(0, length(b)), names(b))
  L[c("training_load", "age:training_load")] <- c(1, a)
  c(age = a, or_lincomb(final, L))
}))
incl1 <- or_all[, "lower"] <= 1 & or_all[, "upper"] >= 1
cat("95% CI for the load OR includes 1 at ages", min(or_all[incl1, "age"]), "to",
    max(or_all[incl1, "age"]), "| players aged 17-18:", sum(q1$age <= 18), "\n")
# The CI includes 1 from age 19 to 25, so the clear positive association starts at
# age 26. At ages 17-18 the CI is just below 1, but only 30 players are that young.

# (b) Crossover age: where the load-injury association changes sign
#     solve b_load + b_int * age = 0  =>  age* = -b_load / b_int
#     95% CI by the delta method, using the covariance matrix
V <- vcov(final)
a_star <- unname(-b["training_load"] / b["age:training_load"])
grad   <- c(-1 / b["age:training_load"], b["training_load"] / b["age:training_load"]^2)
Vs     <- V[c("training_load", "age:training_load"), c("training_load", "age:training_load")]
se_a   <- sqrt(as.numeric(t(grad) %*% Vs %*% grad))
cat("Crossover age:", round(a_star, 2), " 95% CI:",
    round(a_star - 1.96 * se_a, 2), "to", round(a_star + 1.96 * se_a, 2), "\n")

# (c) Previous injuries odds ratio
cat("OR per previous injury:", round(exp(b["prev_injuries"]), 2), " 95% CI:",
    round(exp(confint.default(final)["prev_injuries", ]), 2), "\n")

# (d) Predicted injury probability by load for different ages
#     (CIs on the logit scale, then transformed)
grid <- expand.grid(training_load = 1:5, age = c(20, 25, 30, 33), prev_injuries = 1)
pr <- predict(final, newdata = grid, type = "link", se.fit = TRUE)
grid$prob  <- plogis(pr$fit)
grid$lower <- plogis(pr$fit - 1.96 * pr$se.fit)
grid$upper <- plogis(pr$fit + 1.96 * pr$se.fit)
print(round(grid, 3))

save_wk("w04_predicted_risk", width = 1200, height = 900, {
  ages <- c(20, 25, 30, 33); cols <- c("#1b9e77", "#7570b3", "#d95f02", "#e7298a")
  plot(NA, xlim = c(1, 5), ylim = c(0, max(grid$upper)), xlab = "Training load",
       ylab = "Predicted probability of injury",
       main = "Predicted injury risk by training load and age\n(1 previous injury; 95% CIs)")
  for (k in seq_along(ages)) {
    g <- grid[grid$age == ages[k], ]
    polygon(c(g$training_load, rev(g$training_load)), c(g$lower, rev(g$upper)),
            col = adjustcolor(cols[k], 0.15), border = NA)
    lines(g$training_load, g$prob, col = cols[k], lwd = 2, type = "b", pch = 19)
  }
  legend("topleft", legend = paste("Age", ages), col = cols, lwd = 2, bty = "n")
})
