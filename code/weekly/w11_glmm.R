# =============================================================================
# w11_glmm.R - Data Brief week 11: some data are grouped (players within clubs; matches
# against the same opponent). Does accounting for this change the conclusions?
# (Week 11 practical: glmer, random-effect variance, BLUPs, GLM vs GLMM by AIC.)
# =============================================================================
source("code/00_setup.R")
library(ordinal)
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players; m <- matches
p$tl <- factor(p$training_load, ordered = TRUE); p$mins1000 <- p$minutes_played / 1000

# ---- 1. Injury: random intercept for club --------------------------------------------
g0 <- glm(injured ~ age * training_load + prev_injuries, family = binomial, data = p)
g1 <- glmer(injured ~ age * training_load + prev_injuries + (1 | team), family = binomial, data = p)
summary(g1)                              # club variance ~ 0 (singular): clubs do not differ
c(AIC_glm = AIC(g0), AIC_glmm = AIC(g1))
round(cbind(glm = coef(g0), glmm = fixef(g1)), 3)   # conclusions unchanged
# Model: logit(pi_ij) = x_ij' beta + b_j,  b_j ~ N(0, sigma_club^2)

# ---- 2. Training load: ordinal mixed model with club random intercept -------------------
c0 <- clm(tl ~ position + mins1000, data = p)
c1 <- clmm(tl ~ position + mins1000 + (1 | team), data = p)
summary(c1)
lr <- as.numeric(2 * (logLik(c1) - logLik(c0)))
c(LRT = lr, p_boundary = 0.5 * pchisq(lr, 1, lower.tail = FALSE))  # variance on the boundary
re <- ranef(c1)$team; re$club <- rownames(re); re <- re[order(re[, 1]), ]
save_png("weekly/w11_club_effects_training_load", {
  par(mar = c(4, 9, 2, 1))
  cols <- ifelse(re$club == "Ashford United", "red", "grey40")
  plot(re[, 1], seq_len(nrow(re)), yaxt = "n", pch = 16, col = cols, ylab = "",
       xlab = "Predicted club effect (log-odds of higher load)", main = "Club effects (BLUPs)")
  axis(2, at = seq_len(nrow(re)), labels = re$club, las = 1, cex.axis = 0.6); abline(v = 0, lty = 2)
})

# ---- 3. Minutes played: linear mixed model (lmer) ------------------------------------------
l1 <- lmer(minutes_played ~ position + training_load + (1 | team), data = p)
summary(l1)                              # club SD small relative to residual SD

# ---- 4. Goals: opponent as a random effect (each opponent met twice) ------------------------
long <- rbind(
  data.frame(goals = m$goals_scored,   side = "for",     home = m$home_away, rank = m$opponent_rank),
  data.frame(goals = m$goals_conceded, side = "against", home = m$home_away, rank = m$opponent_rank))
long$side <- factor(long$side, levels = c("against", "for"))
long$home_s <- ifelse(long$side == "for", 1, -1) * (long$home == "Home")
long$rank_s <- ifelse(long$side == "for", 1, -1) * long$rank
gl0 <- glm(goals ~ side + home_s + rank_s, family = poisson, data = long)
gl1 <- glmer(goals ~ side + home_s + rank_s + (1 | rank), family = poisson, data = long)
summary(gl1)
c(AIC_glm = AIC(gl0), AIC_glmm = AIC(gl1))
