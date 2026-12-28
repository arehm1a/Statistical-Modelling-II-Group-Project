# =============================================================================
# w03_week3_logistic_regression.R - Q1, week 3 method            OWNER: Ian (B)
# Week 3: logistic regression, odds ratios, Wald tests and LRTs
# (Data Brief lab week 4). Purpose: answer the first half of Q1 - which player
# characteristics are associated with injury risk?
# =============================================================================
source("code/ian_q1/w00_setup.R")
library(MASS)   # profile-likelihood confidence intervals for GLMs

# ---- 1. Full main-effects model ---------------------------------------------------
full <- glm(injured ~ age + training_load + prev_injuries + minutes_played + bmi + position,
            family = binomial, data = q1)
print(summary(full))                             # Wald z-tests
null <- glm(injured ~ 1, family = binomial, data = q1)
print(lrt(null, full))                           # LRT against the null model

# ---- 2. Variable selection --------------------------------------------------------
print(drop1(full, test = "Chisq"))               # LRT for each term
step_fit <- step(full, direction = "backward", trace = 1)   # AIC cross-check
print(formula(step_fit))

main <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = q1)
print(lrt(main, full)) # joint LRT: drop minutes, BMI and position together

# ---- 3. Functional form: is a linear term on the logit scale adequate? -----------
print(lrt(main, glm(injured ~ age + factor(training_load) + prev_injuries,
                    family = binomial, data = q1)))   # training load as factor
print(lrt(main, glm(injured ~ age + training_load + factor(prev_injuries),
                    family = binomial, data = q1)))   # previous injuries as factor

# ---- 4. Wald vs LRT (week 3: they need not agree) ----------------------------------
print(summary(main)$coefficients)
print(drop1(main, test = "Chisq"))

# ---- 5. Odds ratios with 95% confidence intervals ----------------------------------
or_table <- cbind(OR = exp(coef(main)), exp(confint.default(main)), exp(confint(main)))
colnames(or_table) <- c("OR", "Wald_2.5", "Wald_97.5", "Profile_2.5", "Profile_97.5")
print(round(or_table, 3))
write.csv(round(or_table, 3), file.path(wk_out, "w03_main_effects_odds_ratios.csv"))

# Interpretation (main-effects model):
# - each extra previous injury multiplies the odds of injury by exp(beta)
# - each extra year of age multiplies the odds by exp(beta)
# - each extra training-load point multiplies the odds by exp(beta)
# Week 4 shows the training-load association depends on age, so the load OR
# here is an average over ages and should not be reported on its own.
