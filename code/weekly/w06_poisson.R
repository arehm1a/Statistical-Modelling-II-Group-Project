# =============================================================================
# w06_poisson.R - Data Brief week 6: count outcomes with Poisson regression
# (Week 6 practical style: links, LRT, GOF, residuals, Cook's distance, overdispersion).
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
m <- matches; p <- players

# ---- 1. Ashford goals scored ----------------------------------------------------------
gs <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = m)
summary(gs)
drop1(gs, test = "Chisq")
anova(gs, update(gs, . ~ . + home_away:opponent_rank), test = "Chisq")
round(exp(cbind(RR = coef(gs), confint(gs))), 3)            # rate ratios
gof(gs)                                                       # deviance GOF + Pearson dispersion

save_png("weekly/w06_goals_scored_diagnostics", {
  par(mfrow = c(1, 3))
  plot(fitted(gs), rstandard(gs), xlab = "Fitted", ylab = "Std. deviance residual",
       main = "Residuals vs fitted"); abline(h = c(-2, 0, 2), lty = c(3, 2, 3))
  qqnorm(rstandard(gs)); qqline(rstandard(gs))
  plot(cooks.distance(gs), type = "h", ylab = "Cook's distance", main = "Cook's distance")
  abline(h = 4 / nrow(m), lty = 2)
})
m[which.max(cooks.distance(gs)), ]                            # the 8-0
round(cbind(all = coef(gs), without_8_0 = coef(update(gs, data = subset(m, goals_scored < 8)))), 3)

# Link comparison (Week 6 practical: log vs sqrt)
gs_sqrt <- glm(goals_scored ~ home_away + opponent_rank, family = poisson(link = "sqrt"), data = m)
c(log = AIC(gs), sqrt = AIC(gs_sqrt))

# ---- 2. Goals conceded -----------------------------------------------------------------------
gc <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = m)
round(exp(cbind(RR = coef(gc), confint(gc))), 3)
gof(gc)                                                       # dispersion < 1: underdispersion

# ---- 3. Previous injuries as a count (players) -----------------------------------------------
pi_m <- glm(prev_injuries ~ age + position + bmi + training_load, family = poisson, data = p)
drop1(pi_m, test = "Chisq")
gof(pi_m)                                                     # Pearson dispersion > 1?
pi_q  <- glm(prev_injuries ~ age + position + bmi + training_load, family = quasipoisson, data = p)
pi_nb <- glm.nb(prev_injuries ~ age + position + bmi + training_load, data = p)
round(cbind(pois_se = sqrt(diag(vcov(pi_m))), quasi_se = sqrt(diag(vcov(pi_q)))), 3)
c(AIC_poisson = AIC(pi_m), AIC_negbin = AIC(pi_nb))
# Excess zeros? observed vs expected number of players with 0 previous injuries
c(observed = sum(p$prev_injuries == 0), expected = sum(dpois(0, fitted(pi_m))))
# NOTE: overdispersed and no covariate signal -> not chosen as a report question.
