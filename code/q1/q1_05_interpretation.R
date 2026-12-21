# =============================================================================
# q1_05_interpretation.R - Q1 results for the reader             OWNER: Mahin (A)
# Goal: turn the final model into plain-language effects WITH uncertainty.
# Output: odds_ratios.csv, predicted_probs.csv, predicted_risk.png,
#         ashford_squad_risk.csv
# =============================================================================
source("code/q1/q1_00_model_spec.R")

# ---- 1. Odds ratios with 95% profile-likelihood CIs ----------------------------
# With an interaction, the load effect depends on age (and vice versa). Moving the
# zero point of age (or load) makes the main effect the effect at that value, so
# confint() gives its profile interval directly.
or_at <- function(term, age0 = 25, load0 = 3, per = 1) {
  d <- transform(q1, a = (age - age0) / (if (term == "a") per else 1), l = training_load - load0)
  fit <- glm(injured ~ a * l + prev_injuries, family = binomial, data = d)
  round(exp(c(coef(fit)[[term]], suppressMessages(confint(fit, parm = term)))), 2)
}
or_tab <- rbind(
  t(sapply(c(20, 25, 30, 34), function(a) or_at("l", age0 = a))),
  t(sapply(c(2, 3, 4), function(l) or_at("a", load0 = l, per = 5))),
  or_at("prev_injuries"))
or_tab <- data.frame(
  effect = c(paste("One level higher training load, at age", c(20, 25, 30, 34)),
             paste("Five years older, at training load", c(2, 3, 4)), "One more previous injury"),
  OR = or_tab[, 1], lower = or_tab[, 2], upper = or_tab[, 3])
or_tab
write.csv(or_tab, file.path(q1_out, "odds_ratios.csv"), row.names = FALSE)

# ---- 2. Predicted probabilities ------------------------------------------------
# Loads 2-4 cover 530 of the 620 players; load 1 has only 20, so curves there
# would be extrapolation.
table(q1$training_load)
grid <- expand.grid(age = 17:36, training_load = 2:4, prev_injuries = 0)
grid$age_c <- grid$age - 25; grid$load_c <- grid$training_load - 3
pr <- predict(m_final, newdata = grid, type = "link", se.fit = TRUE)
grid$p  <- plogis(pr$fit)
grid$lo <- plogis(pr$fit - 1.96 * pr$se.fit); grid$hi <- plogis(pr$fit + 1.96 * pr$se.fit)
probs <- subset(grid, age %in% c(20, 25, 30, 34), c(age, training_load, p, lo, hi))
probs[, 3:5] <- round(100 * probs[, 3:5], 1); probs
write.csv(probs, file.path(q1_out, "predicted_probs.csv"), row.names = FALSE)

save_png("q1/predicted_risk", width = 1000, height = 560, {
  par(mar = c(4.2, 4.2, 0.8, 0.8))
  cols <- c("#1b7837", "#4d4d4d", "#b2182b")
  plot(NA, xlim = c(17, 36), ylim = c(0, 70), xlab = "Age (years)",
       ylab = "Predicted probability of injury (%)")
  for (k in 1:3) {
    s <- grid[grid$training_load == k + 1, ]
    polygon(c(s$age, rev(s$age)), 100 * c(s$lo, rev(s$hi)),
            col = adjustcolor(cols[k], 0.18), border = NA)
    lines(s$age, 100 * s$p, lty = k, lwd = 2.5, col = cols[k])
  }
  legend("topleft", paste("Training load", 4:2), lty = 3:1, lwd = 2.5, col = rev(cols), bty = "n")
})

# ---- 3. For the client: Ashford United squad risk profile ------------------------
ash <- q1[q1$team == "Ashford United", ]
ash$risk <- predict(m_final, newdata = ash, type = "response")
ash_tab <- ash[order(-ash$risk), c("position", "age", "training_load", "prev_injuries", "injured", "risk")]
ash_tab$risk <- round(ash_tab$risk, 2)
head(ash_tab, 8)
write.csv(ash_tab, file.path(q1_out, "ashford_squad_risk.csv"), row.names = FALSE)
c(expected_injuries = sum(ash$risk), observed_injuries = sum(ash$injured), players = nrow(ash))
