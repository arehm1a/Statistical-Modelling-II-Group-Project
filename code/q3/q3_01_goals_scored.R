# Q3 - goals scored
# Run from the project root with source("code/q3/q3_01_goals_scored.R")
source("code/00_setup.R")
dir.create("outputs/q3", showWarnings = FALSE)
save_table <- function(tab, name) {
  write.csv(tab, paste0("outputs/q3/scored_", name, ".csv"), row.names = FALSE)
}

# 1. Match the home and away games using the opponent's final position.
# The order of the rows in the csv shouldn't affect the pairs.
d <- matches[, c("goals_scored", "home_away", "opponent_rank")]
d$venue <- d$home_away  # Away is the reference level in 00_setup.R
stopifnot(nrow(d) == 46, !anyNA(d), all(table(d$opponent_rank, d$venue) == 1))
z <- xtabs(goals_scored ~ opponent_rank + venue, data = d)
r <- as.numeric(rownames(z))
h <- z[, "Home"]
a <- z[, "Away"]
gap <- h - a
n <- length(r)
save_table(data.frame(rank = r, home = h, away = a, home_minus_away = gap),
           "pairs")
print(colMeans(z))
print(table(gap))

# 2. Poisson regression. At x = 0 the opponent finished 12th.
# A one-unit increase in x means they finished five places lower.
d$x <- (d$opponent_rank - 12) / 5
venue_only <- glm(goals_scored ~ venue, family = poisson, data = d)
rank_only <- glm(goals_scored ~ x, family = poisson, data = d)
fit <- glm(goals_scored ~ venue + x, family = poisson, data = d)
curve <- update(fit, . ~ . + I(x^2))
interaction_fit <- update(fit, . ~ . + venue:x)

# Does allowing a different slope at home improve the fit?
print(anova(fit, interaction_fit, test = "Chisq"))
print(anova(fit, curve, test = "Chisq"))
print(summary(fit))
save_table(data.frame(term = names(coef(fit)), coefficient = coef(fit),
                      se = sqrt(diag(vcov(fit))), exp_coef = exp(coef(fit))),
           "coefficients")

# As a check, leave out one opponent at a time and predict both games.
# Each model uses the same 44 games for fitting in a given round.
models <- list(venue = venue_only, rank = rank_only, both = fit,
               curve = curve, interaction = interaction_fit)
loss <- matrix(0, nrow = n, ncol = length(models))
for (i in seq_len(n)) {
  train <- d[d$opponent_rank != r[i], ]
  test <- d[d$opponent_rank == r[i], ]
  for (k in seq_along(models)) {
    m <- update(models[[k]], data = train)
    mu <- predict(m, newdata = test, type = "response")
    loss[i, k] <- -sum(dpois(test$goals_scored, mu, log = TRUE))
  }
}

# Each alternative differs from the venue + rank model by one term.
lr <- c(deviance(venue_only) - deviance(fit),
        deviance(rank_only) - deviance(fit), 0,
        deviance(fit) - deviance(curve),
        deviance(fit) - deviance(interaction_fit))
comparison <- data.frame(model = names(models), AIC = sapply(models, AIC),
                         held_out_loss = colSums(loss),
                         df_vs_both = c(1, 1, 0, 1, 1), LR = lr,
                         p = pchisq(lr, df = 1, lower.tail = FALSE))
comparison$p[comparison$model == "both"] <- NA
print(comparison)
save_table(comparison, "models")

# 3. Check dispersion and see which match has the largest Cook's distance.
phi <- sum(residuals(fit, type = "pearson")^2) / df.residual(fit)
j <- which.max(cooks.distance(fit))
print(d[j, ])
save_table(data.frame(rank = d$opponent_rank, venue = d$venue,
                      goals = d$goals_scored, fitted = fitted(fit),
                      std_deviance = rstandard(fit),
                      cooks_d = cooks.distance(fit)), "diagnostics")

# 4. For each club, condition on Ashford's total goals in the two games.
# If the home rate is R times the away rate, p = R/(1 + R) is the
# probability that a goal came at home. This is the same for each club.
paired <- function(home, away) {
  b <- binom.test(sum(home), sum(home + away), p = 0.5)
  ci <- b$conf.int / (1 - b$conf.int)
  c(gap = mean(home - away), ratio = sum(home) / sum(away),
    lower = ci[1], upper = ci[2], p = b$p.value)
}
pair <- paired(h, a)
print(pair)

# 5. Resample the clubs, keeping the two games together.
# If a club is drawn twice we need both games twice as well.
home_rows <- which(d$venue == "Home")
away_rows <- which(d$venue == "Away")
home_rows <- home_rows[match(r, d$opponent_rank[home_rows])]
away_rows <- away_rows[match(r, d$opponent_rank[away_rows])]
rank_ratio <- function(i) {
  rows <- c(home_rows[i], away_rows[i])
  m <- glm(goals_scored ~ venue + x, family = poisson, data = d[rows, ])
  exp(coef(m)[["x"]])
}
set.seed(6134)
boot <- matrix(NA_real_, nrow = 9999, ncol = 2)
colnames(boot) <- c("gap", "rank_ratio")
for (b in seq_len(nrow(boot))) {
  i <- sample.int(n, size = n, replace = TRUE)
  boot[b, ] <- c(mean(gap[i]), rank_ratio(i))
}
ci <- apply(boot, 2, quantile, probs = c(0.025, 0.975))
print(ci)

# 6. How much does the 8-0 win matter? Repeat the same check for every
# club, always taking out the whole pair to keep the schedule balanced.
loo <- matrix(NA_real_, nrow = n, ncol = 6)
colnames(loo) <- c(names(pair), "rank_ratio")
for (i in seq_len(n)) {
  keep <- seq_len(n) != i
  loo[i, ] <- c(paired(h[keep], a[keep]), rank_ratio(keep))
}
save_table(data.frame(omitted_rank = r, loo), "sensitivity")
print(loo[r == 24, ])

# Numbers used by the group report
key <- c(opponents = length(r), home = sum(h), away = sum(a),
         home_mean = mean(h), away_mean = mean(a),
         higher = sum(gap > 0), tied = sum(gap == 0), lower = sum(gap < 0),
         top8 = mean(z[r <= 8, ]), bottom8 = mean(z[r >= 17, ]),
         gap = mean(gap), gap_lo = ci[1, "gap"], gap_hi = ci[2, "gap"],
         home_ratio = pair[["ratio"]], home_lo = pair[["lower"]],
         home_hi = pair[["upper"]], paired_p = pair[["p"]],
         rank_ratio = exp(coef(fit)[["x"]]), rank_lo = ci[1, "rank_ratio"],
         rank_hi = ci[2, "rank_ratio"], dispersion = phi,
         zeros = sum(d$goals_scored == 0), expected_zeros = sum(exp(-fitted(fit))),
         influential_rank = d$opponent_rank[j],
         fitted_at_max_cook = fitted(fit)[[j]],
         share24 = unname(gap[r == 24] / sum(gap)),
         min_gap = min(loo[, "gap"]), max_gap = max(loo[, "gap"]))
save_table(data.frame(name = names(key), value = unname(key)), "summary")
print(round(key, 4))

# Match scores and fitted means. Offset tied scores horizontally.
png("outputs/q3/scored_pairs.png", width = 6.60, height = 2.64, units = "in",
    res = 360, pointsize = 12, bg = "white",
    type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))

par(mar = c(2.6, 2.6, 0.2, 0.4), mgp = c(1.5, 0.3, 0),
    fg = "#203A50", col.axis = "#203A50", col.lab = "#203A50")
colours <- c("#B64814", "#006D72")
plot(NA, xlim = c(0.45, 24.55), ylim = c(-0.45, 8.5), axes = FALSE,
     xaxs = "i", yaxs = "i", ylab = "Ashford goals",
     xlab = "Opponent's final league position (1 = strongest)")
abline(h = seq(0, 6, 2), col = "#DFE5E9")
axis(1, at = c(1, seq(4, 24, 4)), tick = FALSE)
axis(2, at = seq(0, 8, 2), tick = FALSE, las = 1)
segments(r, a, r, h, col = "#9FAFB9", lwd = 1.6)
for (k in 1:2) {
  grid <- data.frame(venue = levels(d$venue)[k], x = ((1:24) - 12) / 5)
  lines(1:24, predict(fit, grid, type = "response"), col = colours[k],
        lty = c(2, 1)[k], lwd = 2.3)
  points(r + c(-0.22, 0.22)[k] * (h == a), z[, k], pch = c(24, 21)[k],
         bg = colours[k], col = "white", cex = 1.15)
}
legend("topleft", c("Home  ", "Away"), col = rev(colours), bty = "n",
       pch = c(16, 17), lty = 1:2, lwd = 2.3, horiz = TRUE)
text(24, 8, "8 goals", pos = 2, col = colours[2], font = 2)
invisible(dev.off())
