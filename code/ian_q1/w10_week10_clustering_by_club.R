# =============================================================================
# w10_week10_clustering_by_club.R - Q1, week 10 method            OWNER: Ian (B)
# Week 10: hierarchical (mixed) models (Data Brief lab week 11).
# Purpose: players are grouped within 24 clubs, and the week 10 notes warn that
# ignoring clustering can overstate significance. Check whether the Q1
# conclusions survive a club random effect. (Robustness check only; the main
# club analysis of training load belongs to Q2.)
# =============================================================================
source("code/ian_q1/w00_setup.R")
library(lme4)

# Use the spec's centred variables (age_c, load_c) so glmer converges well.
# Centring changes the meaning of the main effects but not the interaction or
# prev_injuries.
glm_c   <- m_final                                       # injured ~ age_c * load_c + prev_injuries
glmm_ri <- glmer(injured ~ age_c * load_c + prev_injuries + (1 | team),
                 family = binomial, data = q1)           # random intercept for club
glmm_rs <- glmer(injured ~ age_c * load_c + prev_injuries + (load_c | team),
                 family = binomial, data = q1,
                 control = glmerControl(optimizer = "bobyqa"))   # + random load slope
summary(glmm_ri)

# ---- 1. Do the fixed effects change? ---------------------------------------------
print(round(cbind(GLM_est  = coef(glm_c),   GLM_se  = sqrt(diag(vcov(glm_c))),
                  GLMM_est = fixef(glmm_ri), GLMM_se = sqrt(diag(as.matrix(vcov(glmm_ri))))), 4))

# ---- 2. Is the club variance component needed? ------------------------------------
# LRT on the boundary of the parameter space: halve the chi-square(1) p-value
lr_ri <- as.numeric(2 * (logLik(glmm_ri) - logLik(glm_c)))
cat("Club random intercept: SD =", round(attr(VarCorr(glmm_ri)$team, "stddev"), 3),
    " LRT =", round(lr_ri, 3),
    " boundary p =", round(0.5 * pchisq(lr_ri, 1, lower.tail = FALSE), 3), "\n")
print(anova(glmm_ri, glmm_rs))   # do clubs differ in the training-load slope?

# The club variance is estimated as exactly 0 ("boundary (singular) fit"
# message). This is a result, not an error: after age, load and injury
# history there is no detectable between-club variation in injury risk, so the
# GLMM reduces to the ordinary GLM (complete pooling, week 10 notes).
cat("Singular fit (club variance = 0)?", isSingular(glmm_ri), "\n")

# Complementary check: club as a fixed effect (23 extra parameters)
cat("Club as fixed effect: "); print(lrt(glm_c, update(glm_c, . ~ . + team)))

# ---- 3. Observed vs expected injuries by club -------------------------------------
# With zero club variance the BLUPs are all 0, so compare each club's observed
# injuries with the number expected from the Q1 model instead.
q1$p_hat <- fitted(glm_c)
club <- data.frame(observed = tapply(q1$injured, q1$team, sum),
                   expected = tapply(q1$p_hat, q1$team, sum),
                   var      = tapply(q1$p_hat * (1 - q1$p_hat), q1$team, sum))
club$z <- (club$observed - club$expected) / sqrt(club$var)
club <- club[order(club$z), ]
print(round(club, 2))
cat("Clubs with |z| > 2:", sum(abs(club$z) > 2),
    "(about", round(0.05 * nrow(club), 1), "expected by chance)\n")
write.csv(round(club, 3), file.path(wk_out, "w10_club_obs_vs_exp.csv"))

save_wk("w10_club_obs_vs_exp", width = 1200, height = 1000, {
  par(mar = c(4, 9, 3, 1))
  y <- seq_len(nrow(club)); is_ash <- rownames(club) == "Ashford United"
  plot(club$z, y, pch = 19, yaxt = "n", xlim = range(c(-3, 3, club$z)),
       xlab = "(Observed - expected) / SE", ylab = "",
       main = "Injuries by club relative to the Q1 model",
       col = ifelse(is_ash, "red", "black"))
  axis(2, at = y, labels = rownames(club), las = 1, cex.axis = 0.7)
  abline(v = c(-2, 0, 2), lty = c(2, 1, 2), col = "grey50")
})

# Conclusion: the club variance is zero and the fixed-effect club test is not
# significant, so clustering by club does not affect the Q1 conclusions.
