# =============================================================================
# w06_weeks6and8_contingency_tables.R - Q1, weeks 6 and 8 methods  OWNER: Ian (B)
# Weeks 6 and 8: contingency tables and log-linear models (Data Brief lab
# weeks 8-9). Purpose: look at injury against categorical characteristics, and
# check the week 4 age x load result with a completely different method.
# =============================================================================
source("code/ian_q1/w00_setup.R")

# ---- 1. Two-way tables and chi-square tests of association --------------------------
for (v in c("position", "high_load", "prev_band", "age_28")) {
  tab <- table(q1[[v]], q1$injured_f)
  cat("\n====", v, "x injured ====\n"); print(tab)
  print(round(prop.table(tab, 1), 3))
  print(chisq.test(tab))
}
# Goalkeepers vs outfield players (small group, so Fisher's exact test as well)
gk_tab <- table(Goalkeeper = q1$gk == 1, Injured = q1$injured_f)
print(gk_tab); print(fisher.test(gk_tab))

# ---- 2. Three-way table: age group x load x injury ------------------------------------
tab3 <- as.data.frame(table(age = q1$age_28, load = q1$high_load, injured = q1$injured_f))
print(xtabs(Freq ~ age + load + injured, data = tab3))

# Log-linear models (Poisson GLMs on the cell counts)
sat      <- glm(Freq ~ age * load * injured, family = poisson, data = tab3)
no3way   <- glm(Freq ~ (age + load + injured)^2, family = poisson, data = tab3)
cond_ind <- glm(Freq ~ age * load + load * injured, family = poisson, data = tab3)
# cond_ind: age and injury conditionally independent given load

print(anova(no3way, sat, test = "Chisq"))   # is the three-way interaction needed?
drop1(no3way, test = "Chisq")               # can any two-way interaction go?
cat("Conditional independence (age _|_ injury | load): deviance",
    round(deviance(cond_ind), 2), "on", df.residual(cond_ind), "df, p =",
    round(pchisq(deviance(cond_ind), df.residual(cond_ind), lower.tail = FALSE), 4), "\n")

# The three-way term in the log-linear model equals the age x load interaction
# in a logistic model for injury on the same table (weeks 6 and 8 notes)
wide <- reshape(tab3, idvar = c("age", "load"), timevar = "injured",
                direction = "wide", v.names = "Freq")
names(wide) <- c("age", "load", "No", "Yes")
logit_grouped <- glm(cbind(Yes, No) ~ age * load, family = binomial, data = wide)
cat("\nLog-linear 3-way term:", round(coef(sat)["age28+:loadHigh:injuredYes"], 4),
    " | logistic age x load term:", round(coef(logit_grouped)["age28+:loadHigh"], 4), "\n")

# ---- 3. Partial vs marginal odds ratios (collapsibility) -------------------------------
odds_ratio <- function(t) (t[2, 2] * t[1, 1]) / (t[2, 1] * t[1, 2])
cat("\nMarginal OR (high vs low load):",
    round(odds_ratio(table(q1$high_load, q1$injured_f)), 2), "\n")
for (a in levels(q1$age_28)) {
  s <- q1[q1$age_28 == a, ]
  cat("Partial OR, age", a, ":", round(odds_ratio(table(s$high_load, s$injured_f)), 2), "\n")
}
# Note for the report: the three-way test uses a coarse age split and has low
# power; the continuous-age interaction in week 4 is the stronger evidence.
