# =============================================================================
# Question 3: how are venue and opponent strength associated with Ashford's goals scored and
# conceded, and how large is the home advantage with each opponent as its own control?
# Set the working directory to this folder, then run: source("q3_goals.R", echo = TRUE)
# Every method is from the MTH6134 lecture notes. The week is given beside each step.
# Comparing both matches against each opponent builds on Luangj's goals-scored analysis.
# =============================================================================
out <- "outputs/q3"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)
num <- c()

# ---- 1. Data ----------------------------------------------------------------
d <- read.csv("data/ashford_matches.csv")
stopifnot(!anyNA(d), table(d$opponent_rank, d$home_away) == 1)   # each opponent once at each venue
d$home     <- as.integer(d$home_away == "Home")
d$rank5    <- (d$opponent_rank - 12) / 5        # one unit = five places lower in the table
d$opponent <- factor(d$opponent_rank)
d$gd       <- d$goals_scored - d$goals_conceded
num["n"] <- nrow(d); num["opponents"] <- nlevels(d$opponent)
num["goals"] <- sum(d$goals_scored + d$goals_conceded)

# ---- 2. Exploratory analysis ------------------------------------------------
d$band <- cut(d$opponent_rank, c(0, 8, 16, 24), labels = c("1-8", "10-16", "17-24"))
eda <- rbind(aggregate(cbind(goals_scored, goals_conceded) ~ band + home, d, mean),
             cbind(band = "All", aggregate(cbind(goals_scored, goals_conceded) ~ home, d, mean)))
eda; save_csv(eda, "eda.csv")
aggregate(cbind(goals_scored, goals_conceded) ~ home, d, var)
s <- d$goals_scored[d$home == 1]; num["home_mean"] <- mean(s); num["home_var"] <- var(s)
s <- d$goals_scored[d$home == 0]; num["away_mean"] <- mean(s); num["away_var"] <- var(s)
# -> For goals scored the variance is larger where the mean is larger: not a normal model (week 2).

# ---- 3. Poisson models and selection (weeks 3 and 5) ------------------------
# Goals scored
scored          <- glm(goals_scored ~ home + rank5, family = poisson, data = d)
scored_no_venue <- glm(goals_scored ~ rank5, family = poisson, data = d)
scored_no_rank  <- glm(goals_scored ~ home, family = poisson, data = d)
scored_interact <- glm(goals_scored ~ home * rank5, family = poisson, data = d)
scored_curve    <- glm(goals_scored ~ home + rank5 + I(rank5^2), family = poisson, data = d)
summary(scored)
# Goals conceded
conceded          <- glm(goals_conceded ~ home + rank5, family = poisson, data = d)
conceded_no_venue <- glm(goals_conceded ~ rank5, family = poisson, data = d)
conceded_no_rank  <- glm(goals_conceded ~ home, family = poisson, data = d)
conceded_interact <- glm(goals_conceded ~ home * rank5, family = poisson, data = d)
conceded_curve    <- glm(goals_conceded ~ home + rank5 + I(rank5^2), family = poisson, data = d)
summary(conceded)
# Likelihood ratio tests: is the bigger model significantly better?
lrt <- function(response, term, small, big) {
  a <- anova(small, big, test = "Chisq")
  data.frame(response, term, LRT = a[2, "Deviance"], df = a[2, "Df"], p = a[2, "Pr(>Chi)"])
}
sel <- rbind(lrt("scored", "venue_by_rank", scored, scored_interact),
             lrt("scored", "curve", scored, scored_curve),
             lrt("scored", "venue", scored_no_venue, scored),
             lrt("scored", "rank", scored_no_rank, scored),
             lrt("conceded", "venue_by_rank", conceded, conceded_interact),
             lrt("conceded", "curve", conceded, conceded_curve),
             lrt("conceded", "venue", conceded_no_venue, conceded),
             lrt("conceded", "rank", conceded_no_rank, conceded))
sel; save_csv(sel, "selection.csv")
# -> Venue and rank are kept for both. No interaction or curve is needed.

# ---- 4. Rate ratios with 95% confidence intervals (week 5) ------------------
# Each opponent as its own control (week 9): every opponent gets its own level in place of rank.
# This allows for anything about an opponent that is the same in both matches.
scored_own   <- glm(goals_scored ~ home + opponent, family = poisson, data = d)
conceded_own <- glm(goals_conceded ~ home + opponent, family = poisson, data = d)
# Repeat without both matches against the bottom club, because of the 8-0 win
without <- droplevels(d[d$opponent_rank != 24, ])
scored_own_24    <- update(scored_own, data = without)
conceded_own_24  <- update(conceded_own, data = without)
scored_24        <- update(scored, data = without)
conceded_24      <- update(conceded, data = without)
rate_ratio <- function(response, effect, fit, term) {
  s <- summary(fit)$coefficients[term, ]
  data.frame(response, effect, RR = exp(s[[1]]), lo = exp(s[[1]] - 1.96 * s[[2]]),
             hi = exp(s[[1]] + 1.96 * s[[2]]), wald_p = s[[4]])
}
rr <- rbind(rate_ratio("scored", "home_own_control", scored_own, "home"),
            rate_ratio("scored", "rank5", scored, "rank5"),
            rate_ratio("scored", "home_own_control_no24", scored_own_24, "home"),
            rate_ratio("scored", "rank5_no24", scored_24, "rank5"),
            rate_ratio("conceded", "home_own_control", conceded_own, "home"),
            rate_ratio("conceded", "rank5", conceded, "rank5"),
            rate_ratio("conceded", "home_own_control_no24", conceded_own_24, "home"),
            rate_ratio("conceded", "rank5_no24", conceded_24, "rank5"))
rr; save_csv(rr, "rate_ratios.csv")
# -> Home and goals conceded is borderline: the interval just includes 1, although the
#    likelihood ratio test gives p = 0.0496. The two tests need not agree (week 3).

# ---- 5. Home advantage in goal difference: normal linear model (week 1) ------
# Goal difference can be negative, so a Poisson model cannot be used for it.
# Opponent is a categorical variable, so home and away are compared within each opponent.
gd <- lm(gd ~ home + opponent, data = d)
num[c("gd", "gd_lo", "gd_hi")] <- c(coef(gd)["home"], confint(gd, "home"))
num["gd_p"] <- summary(gd)$coefficients["home", 4]
gd24 <- lm(gd ~ home + opponent, data = without)
num[c("gd24", "gd24_lo", "gd24_hi")] <- c(coef(gd24)["home"], confint(gd24, "home"))
pdf(file.path(out, "goal_difference_diagnostics.pdf"), width = 7, height = 3.5)
par(mfrow = c(1, 2)); plot(fitted(gd), rstudent(gd), xlab = "Fitted values", ylab = "Studentised residuals")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2)); qqnorm(rstudent(gd)); qqline(rstudent(gd))
dev.off()
num["gd_max_rstudent"] <- max(abs(rstudent(gd)))
largest <- abs(rstudent(gd)) > 3; d[largest, ]; num["gd_over3"] <- sum(largest)
num["gd_over3_rank24"] <- sum(largest & d$opponent_rank == 24)
num["gd24_max_rstudent"] <- max(abs(rstudent(gd24)))
# -> Spread is even and the points follow the line, except the two matches against the bottom club.

# ---- 6. Wins: McNemar's test for matched pairs (week 9) ----------------------
home <- d[d$home == 1, ]; home <- home[order(home$opponent_rank), ]
away <- d[d$home == 0, ]; away <- away[order(away$opponent_rank), ]
wins <- table(home_win = home$gd > 0, away_win = away$gd > 0); wins
mc <- mcnemar.test(wins); mc
num[c("win_home_only", "win_away_only")] <- c(wins["TRUE", "FALSE"], wins["FALSE", "TRUE"])
num["mcnemar_p"] <- mc$p.value
diff <- home$gd - away$gd; num[c("better", "same", "worse")] <- c(sum(diff > 0), sum(diff == 0), sum(diff < 0))

# ---- 7. Model fit (weeks 4 and 5) -------------------------------------------
check <- function(response, fit) {
  data.frame(response, deviance = deviance(fit), df = df.residual(fit),
             deviance_p = pchisq(deviance(fit), df.residual(fit), lower.tail = FALSE),
             dispersion = sum(residuals(fit, type = "pearson")^2) / df.residual(fit),
             residuals_over_2 = sum(abs(rstandard(fit)) > 2), max_fitted = max(fitted(fit)),
             max_cook = max(cooks.distance(fit)))
}
checks <- rbind(check("scored", scored), check("conceded", conceded))
checks; save_csv(checks, "fit.csv")
# -> No sign of misfit, but expected goals are below 5, so the deviance test is only a guide (week 4).
#    Dispersion is not above 1, so there is no overdispersion to correct.
num["cook_limit"] <- 8 / (nrow(d) - 2 * 3)
# Goals conceded vary less than a Poisson model expects. Allowing for that (week 5: quasi-Poisson
# model with an F-test) would make the evidence for venue stronger, so the Poisson results are cautious.
quasi <- glm(goals_conceded ~ home + rank5, family = quasipoisson, data = d)
summary(quasi); drop1(quasi, test = "F")

# ---- 8. Expected goals against a mid-table opponent (rank 12) ----------------
new <- data.frame(home = 1:0, rank5 = 0)
expected_goals <- function(response, fit) {
  p <- predict(fit, new, se.fit = TRUE)         # on the log scale, then exponentiated
  data.frame(response, home = new$home, est = exp(p$fit), lo = exp(p$fit - 1.96 * p$se.fit),
             hi = exp(p$fit + 1.96 * p$se.fit))
}
expected <- rbind(expected_goals("scored", scored), expected_goals("conceded", conceded))
expected; save_csv(expected, "expected_rank12.csv")
num

# ---- 9. Figure: goals in each match and the fitted Poisson models ------------
pdf(file.path(out, "goals.pdf"), width = 3.15, height = 2.6, pointsize = 9)
layout(1:2, heights = c(1.5, 1.2)); cols <- c("#2166AC", "#B2182B")       # away, home
for (y in c("goals_scored", "goals_conceded")) {
  top <- y == "goals_scored"; fit <- if (top) scored else conceded
  par(mar = c(if (top) 0.5 else 2.7, 2.6, 0.2, 0.2), mgp = c(1.5, 0.4, 0), tcl = -0.25, las = 1)
  plot(NA, xlim = c(1, 24), ylim = c(0, if (top) 8.3 else 3.3), xaxt = "n", yaxt = "n",
       xlab = if (top) "" else "Opponent's final rank (1 = strongest)", ylab = if (top) "Scored" else "Conceded")
  axis(1, c(1, 6, 12, 18, 24), labels = !top); axis(2, if (top) seq(0, 8, 2) else 0:3)
  same <- home[[y]] == away[[y]]
  segments(home$opponent_rank, home[[y]], home$opponent_rank, away[[y]], col = "grey70")
  for (h in 0:1) {
    lines(1:24, predict(fit, data.frame(home = h, rank5 = (1:24 - 12) / 5), type = "response"),
          col = cols[h + 1], lwd = 1.6, lty = 2 - h)
    m <- if (h == 1) home else away
    points(m$opponent_rank + ifelse(same, c(-0.25, 0.25)[h + 1], 0), m[[y]], pch = c(21, 16)[h + 1],
           bg = "white", col = cols[h + 1], cex = 0.85)
  }
  if (top) legend("topleft", c("Home", "Away"), col = rev(cols), pch = c(16, 21), lty = 1:2, lwd = 1.6, bty = "n")
}
dev.off()
save_csv(data.frame(name = names(num), value = unname(num)), "numbers.csv")
