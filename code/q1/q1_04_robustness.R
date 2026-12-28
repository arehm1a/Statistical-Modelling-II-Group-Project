# =============================================================================
# q1_04_robustness.R - Q1 sensitivity analyses              OWNER: Ian (B)
# Goal: show the headline is not an artefact. Each check = one sentence in report.
# =============================================================================
source("code/q1/q1_00_model_spec.R")

# ---- 1. Club effect: random intercept for team (week 10) ---------------------
f_final_re <- update(f_final, . ~ . + (1 | team))
g_team <- glmer(f_final_re, family = binomial, data = q1)
summary(g_team)                       # expect variance ~ 0 (singular fit)
# fixed effects unchanged?
round(cbind(glm = coef(m_final), glmm = fixef(g_team)), 3)

# ---- 2. Goalkeepers: does the age effect differ for GKs? ---------------------
m_gk <- fit_q1(f_gk_sens)
anova(m_final, m_gk, test = "Chisq")
summary(m_gk)
# how many older GKs? (small n caveat)
table(q1$gk, cut(q1$age, c(16, 23, 27, 37)))

# ---- 3. Training load as a factor inside the interaction ---------------------
m_fac      <- fit_q1(injured ~ age_c * factor(training_load) + prev_injuries)
m_fac_main <- fit_q1(injured ~ age_c + factor(training_load) + prev_injuries)
anova(m_fac_main, m_fac, test = "Chisq")

# ---- 4. Adding back the dropped covariates does not change the headline ------
m_adj <- fit_q1(update(f_final, . ~ . + position + bmi + mins1000))
round(cbind(final = coef(m_final), adjusted = coef(m_adj)[names(coef(m_final))]), 3)

# Summary of checks 1 to 4:
# 1. Club: the estimated variance is 0, so the fixed effects do not change.
# 2. Goalkeepers: a separate age association improves the fit (LRT 8.75, 2 df,
#    p = 0.013) but rests on 12 goalkeepers older than 27. Sensitivity check only.
# 3. Load as a factor: the age by load interaction is still present (p = 0.002).
# 4. Dropped covariates: adding them back leaves the interaction at 0.111.

# ---- 5. Is the age effect at low load real, or an artefact of linearity? -----
# Final model implies risk FALLS with age at load 1 (OR per 5 yrs ~0.47). Check
# raw data:
age_group <- cut(q1$age, c(16, 22, 26, 30, 37))
low_load  <- q1$training_load <= 2
table(age_group, low_load)
round(tapply(q1$injured[low_load], age_group[low_load], mean), 2)
# Alternative: age effect only at higher loads (no negative slope forced at load 1)
m_alt <- glm(injured ~ age_c + age_c:I(training_load >= 4) +
               I(training_load >= 4) + prev_injuries, family = binomial, data = q1)
AIC(m_final, m_alt)
# Conclusion: the raw rates at low load are roughly flat (11%, 14%, 11%, 8%) and
# only 12 of these players are over 30. The two models have similar AIC (535.3 and
# 537.0), so any fall in risk with age at low load is uncertain and is not reported
# as a finding.
