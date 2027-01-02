# =============================================================================
# Question 2: which player characteristics are associated with training load, and do clubs
# differ in the loads they set once position and playing time are taken into account?
# Set the working directory to this folder, then run: source("q2_training_load.R", echo = TRUE)
# Every method is from the MTH6134 lecture notes. The week is given beside each step.
# The model with clubs, the proportional odds check, the multinomial comparison and the
# observed v fitted figure build on Abdur's Q2 analysis.
# =============================================================================
library(MASS)                                   # polr(), week 9
library(nnet)                                   # multinom(), week 9
library(lme4)                                   # glmer(), week 10
out <- "outputs/q2"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)
num <- c()

# ---- 1. Data ----------------------------------------------------------------
d <- read.csv("data/league_players.csv")
stopifnot(!anyNA(d))
d$load     <- factor(d$training_load, levels = 1:5, ordered = TRUE)
d$position <- factor(d$position, levels = c("DEF", "MID", "FWD", "GK"))  # defenders = baseline
d$team     <- relevel(factor(d$team), ref = "Ashford United")
d$mins     <- (d$minutes_played - 2500) / 1000                           # per 1,000 minutes
d$high     <- as.integer(d$training_load >= 4)
num["n"] <- nrow(d); num["clubs"] <- nlevels(d$team)

# ---- 2. Exploratory analysis ------------------------------------------------
d$third <- cut(d$minutes_played, quantile(d$minutes_played, 0:3 / 3), include.lowest = TRUE,
               labels = c("Low", "Mid", "High"))
by_third <- 100 * tapply(d$high, d$third, mean); by_third
num[c("high_low_third", "high_top_third")] <- by_third[c(1, 3)]
mean_min <- tapply(d$minutes_played, d$position, mean); mean_min
num["fwd_minutes"] <- mean_min["FWD"]; num["all_minutes"] <- mean(d$minutes_played)
low <- 100 * tapply(d$training_load <= 2, list(d$position, d$third), mean); low
num["low_fwd"] <- low["FWD", "Low"]; num["low_def"] <- low["DEF", "Low"]
club_high <- 100 * tapply(d$high, d$team, mean); sort(club_high)
num[c("club_min", "club_max")] <- range(club_high)

# ---- 3. Model selection (week 9 model, week 3 likelihood ratio tests) --------
# Ordered response, so a proportional odds model. Clubs are in from the start because the
# question is about clubs and about players within them.
# At each step, test dropping each term and remove the one with the largest p-value.
step1 <- polr(load ~ position + mins + team + age + bmi + prev_injuries, data = d, Hess = TRUE)
test1 <- drop1(step1, test = "Chisq"); test1    # body mass index: largest p (0.24), drop
step2 <- update(step1, . ~ . - bmi)
test2 <- drop1(step2, test = "Chisq"); test2    # age: largest p (0.19), drop
step3 <- update(step2, . ~ . - age)
test3 <- drop1(step3, test = "Chisq"); test3    # previous injuries: largest p (0.17), drop
final <- polr(load ~ position + mins + team, data = d, Hess = TRUE)
test4 <- drop1(final, test = "Chisq"); test4    # all p < 0.05, keep
# Table of the steps: one row from each test
get_row <- function(test, term, decision)
  data.frame(term, LRT = test[term, "LRT"], df = test[term, "Df"], p = test[term, "Pr(>Chi)"], decision)
steps <- rbind(get_row(test1, "bmi", "dropped"), get_row(test2, "age", "dropped"),
               get_row(test3, "prev_injuries", "dropped"), get_row(test4, "position", "kept"),
               get_row(test4, "mins", "kept"), get_row(test4, "team", "kept"))
steps; save_csv(steps, "selection.csv")
no_clubs <- polr(load ~ position + mins, data = d, Hess = TRUE)
# Likelihood ratio test p-value: the fall in deviance against chi-squared (week 3)
lrt_p <- function(small, big)
  pchisq(deviance(small) - deviance(big), df.residual(small) - df.residual(big), lower.tail = FALSE)
num["aic_final"] <- AIC(final); num["aic_no_clubs"] <- AIC(no_clubs)
num["curve_p"] <- lrt_p(final, update(final, . ~ . + I(mins^2)))
num["interaction_p"] <- lrt_p(final, update(final, . ~ . + position:mins))
# -> Clubs are kept by the likelihood ratio test, but AIC is lower without them because they
#    cost 23 parameters. The report gives both.

# ---- 4. Odds ratios with 95% confidence intervals (week 9) ------------------
or_table <- function(fit, model) {
  s <- summary(fit)$coefficients[c("mins", "positionFWD", "positionMID", "positionGK"), ]
  data.frame(model, effect = rownames(s), OR = exp(s[, 1]), lo = exp(s[, 1] - 1.96 * s[, 2]),
             hi = exp(s[, 1] + 1.96 * s[, 2]), row.names = NULL)
}
ors <- rbind(or_table(final, "with_clubs"), or_table(no_clubs, "without_clubs"))
ors; save_csv(ors, "odds_ratios.csv")
# Chance of load 4 or 5 for an Ashford midfielder: 1 - P(Y <= 3) = expit(eta - mu_3)
chance_high <- function(position, minutes) {
  b <- c(coef(final), final$zeta); V <- vcov(final)
  w <- setNames(numeric(length(b)), names(b))
  w["mins"] <- (minutes - 2500) / 1000; w["3|4"] <- -1
  if (position != "DEF") w[paste0("position", position)] <- 1
  est <- sum(w * b); se <- sqrt(drop(w %*% V[names(b), names(b)] %*% w))
  100 * plogis(est + c(0, -1.96, 1.96) * se)
}
ch <- data.frame(minutes = c(1500, 3500), rbind(chance_high("MID", 1500), chance_high("MID", 3500)))
names(ch)[2:4] <- c("est", "lo", "hi"); ch; save_csv(ch, "ashford_midfielder.csv")

# ---- 5. Is one odds ratio enough? (week 9) ----------------------------------
# For a fixed cut-off the model is a logistic regression (week 9), so fit one at each cut-off
# and see whether the odds ratios agree. Clubs are left out: loads 1 and 5 are too rare in them.
cuts <- do.call(rbind, lapply(2:5, function(k) {
  s <- summary(glm(I(training_load >= k) ~ position + mins, family = binomial, data = d))$coefficients
  s <- s[c("mins", "positionFWD"), ]
  data.frame(load_at_least = k, effect = rownames(s), OR = exp(s[, 1]), lo = exp(s[, 1] - 1.96 * s[, 2]),
             hi = exp(s[, 1] + 1.96 * s[, 2]), row.names = NULL)
}))
cuts; save_csv(cuts, "odds_ratio_by_cutoff.csv")
num["n_load1"] <- sum(d$training_load == 1)
# The multinomial model does not assume proportional odds
nominal <- multinom(load ~ position + mins, data = d, trace = FALSE, maxit = 1000)
num["aic_multinomial"] <- AIC(nominal)
# -> Minutes: similar at each cut-off. Forwards: clear for load 3 or more and for load 5,
#    but not for load 2 or more or load 4 or more, so one odds ratio is only a summary.
#    The simpler model has the lower AIC, so it is kept.

# ---- 6. Observed and fitted loads (weeks 4 and 9) ---------------------------
d$fit_high <- rowSums(predict(final, type = "probs")[, 4:5])
fit <- aggregate(cbind(high, fit_high) ~ position + third, d, mean)
fit$n <- aggregate(high ~ position + third, d, length)$high
fit$gap <- 100 * (fit$high - fit$fit_high); fit; save_csv(fit, "fit.csv")
num["max_gap"] <- max(abs(fit$gap[fit$n >= 10]))
# The same check for low loads (1-2)
d$low <- as.integer(d$training_load <= 2); d$fit_low <- rowSums(predict(final, type = "probs")[, 1:2])
fit_low <- aggregate(cbind(low, fit_low) ~ position + third, d, mean)
fit_low$n <- fit$n; fit_low$gap <- 100 * (fit_low$low - fit_low$fit_low)
fit_low; save_csv(fit_low, "fit_low.csv")
num["max_gap_low"] <- max(abs(fit_low$gap[fit_low$n >= 10]))

# ---- 7. How much do clubs differ? (week 10) ---------------------------------
# Random intercept for club in a logistic model for a high load (4-5). Extreme clubs are
# pulled towards the average, which allows for having only about 26 players in each.
re  <- glmer(high ~ position + mins + (1 | team), family = binomial, data = d)
glm0 <- glm(high ~ position + mins, family = binomial, data = d)
summary(re); num["aic_re"] <- AIC(re); num["aic_glm"] <- AIC(glm0)
num["club_sd"] <- sqrt(as.numeric(VarCorr(re)$team))
b <- ranef(re)$team; clubs <- data.frame(club = rownames(b), chance = 100 * plogis(fixef(re)[[1]] + b[, 1]))
clubs <- clubs[order(clubs$chance), ]; clubs; save_csv(clubs, "clubs.csv")   # defender, 2,500 minutes
num[c("re_min", "re_max")] <- range(clubs$chance)
num["re_ashford"] <- clubs$chance[clubs$club == "Ashford United"]
# Does the club test depend on one club? Repeat it leaving out each club in turn.
leave_out <- sapply(levels(d$team), function(x) {
  e <- droplevels(d[d$team != x, ])
  small <- polr(load ~ position + mins, data = e); big <- polr(load ~ position + mins + team, data = e)
  lrt_p(small, big)
})
sort(leave_out); num["club_p_max"] <- max(leave_out); num["clubs_over"] <- sum(leave_out > 0.05)

# ---- 8. Ashford: observed loads against those expected from position and minutes -
ash <- d$team == "Ashford United"
num["ash_n"] <- sum(ash); num["ash_low"] <- sum(d$training_load[ash] <= 2)
num["ash_low_exp"] <- sum(predict(no_clubs, type = "probs")[ash, 1:2])
num

# ---- 9. Figure: observed and fitted high loads ------------------------------
pdf(file.path(out, "observed_fitted.pdf"), width = 3.75, height = 2.4, pointsize = 9)
par(mfrow = c(2, 2), mar = c(2.1, 2.3, 1.2, 0.3), oma = c(1, 1.1, 1.1, 0), mgp = c(1.4, 0.4, 0),
    tcl = -0.2, las = 1, cex = 0.85)
names_long <- c(DEF = "Defenders", MID = "Midfielders", FWD = "Forwards", GK = "Goalkeepers")
for (p in levels(d$position)) {
  g <- fit[fit$position == p, ]; g$high[g$n < 10] <- NA; g$fit_high[g$n < 10] <- NA
  plot(1:3 - 0.06, 100 * g$high, pch = 16, ylim = c(0, 75), xlim = c(0.7, 3.3), xaxt = "n", yaxt = "n",
       xlab = "", ylab = "", col = "#153C64", main = "")
  points(1:3 + 0.06, 100 * g$fit_high, pch = 2, col = "#B2182B")
  axis(1, 1:3, paste0(c("Low", "Mid", "High"), "\n(", g$n, ")"), padj = 0.35, cex.axis = 0.85)
  axis(2, c(0, 25, 50, 75)); mtext(names_long[p], 3, 0.15, font = 2, cex = 0.8)
}
mtext("Players on load 4 or 5 (%)", 2, 0.1, outer = TRUE, las = 0, cex = 0.8)
mtext("Third of minutes played (number of players)", 1, -0.1, outer = TRUE, cex = 0.8)
par(fig = c(0, 1, 0, 1), oma = rep(0, 4), mar = rep(0, 4), new = TRUE); plot.new()
legend("top", c("Observed", "Fitted"), pch = c(16, 2), col = c("#153C64", "#B2182B"), horiz = TRUE,
       bty = "n", inset = -0.02, cex = 0.85)
dev.off()
save_csv(data.frame(name = names(num), value = unname(num)), "numbers.csv")
