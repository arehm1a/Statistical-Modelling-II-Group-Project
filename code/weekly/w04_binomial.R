# =============================================================================
# w04_binomial.R - Data Brief week 4: a binary outcome (injury) with logistic
# regression (Week 4 practical style: ORs, Wald vs profile CIs, links, grouping).
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players

# ---- 1. One covariate at a time (odds ratios with both CI types) --------------------
m_prev <- glm(injured ~ prev_injuries, family = binomial, data = p)
summary(m_prev)
exp(coef(m_prev))                       # odds ratio per extra previous injury
exp(confint.default(m_prev))            # Wald (asymptotic) CI
exp(confint(m_prev))                    # profile-likelihood CI

# ---- 2. Several covariates; LRT (drop1) for each term given the others ----------------
m_all <- glm(injured ~ age + training_load + prev_injuries + position + bmi + minutes_played,
             family = binomial, data = p)
summary(m_all)
drop1(m_all, test = "Chisq")
m_red <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = p)
anova(m_red, m_all, test = "Chisq")     # joint test of the dropped terms
round(exp(cbind(OR = coef(m_red), confint(m_red))), 3)

# ---- 3. Link functions: logit vs probit vs complementary log-log ------------------------
links <- c("logit", "probit", "cloglog")
fits  <- lapply(links, function(l) glm(injured ~ age + training_load + prev_injuries,
                                       family = binomial(link = l), data = p))
data.frame(link = links, deviance = sapply(fits, deviance), AIC = sapply(fits, AIC))
# Similar fit across links -> logit preferred for its odds-ratio interpretation.

# ---- 4. Grouped vs ungrouped data -------------------------------------------------------
# Grouping by previous injuries gives counts out of n: same estimates, but now the
# residual deviance is a usable goodness-of-fit statistic (few groups, large n each).
g <- aggregate(cbind(inj = injured, n = 1) ~ prev_injuries, data = p, FUN = sum)
g
m_grp <- glm(cbind(inj, n - inj) ~ prev_injuries, family = binomial, data = g)
rbind(ungrouped = coef(m_prev), grouped = coef(m_grp))
c(deviance = deviance(m_grp), df = df.residual(m_grp),
  p_value = pchisq(deviance(m_grp), df.residual(m_grp), lower.tail = FALSE))

# ---- 5. Fitted curves -------------------------------------------------------------------
save_png("weekly/w04_fitted_prev_injuries", {
  plot(g$prev_injuries, g$inj / g$n, pch = 16, cex = sqrt(g$n) / 5, ylim = c(0, 0.6),
       xlab = "Previous injuries", ylab = "Proportion injured",
       main = "Observed proportions (size ~ n) and logistic fit")
  xs <- seq(0, 4, 0.05)
  lines(xs, predict(m_prev, data.frame(prev_injuries = xs), type = "response"), lwd = 2)
})
