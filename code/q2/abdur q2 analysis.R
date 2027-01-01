# MTH6134 group analysis: player training load
# Week 9: proportional odds; Week 3: nested likelihood-ratio tests
# Open this script in RStudio and click Source then select league_players.csv

# Select the dataset using R's file-selection window.
cat("Please select league_players.csv.\n")
csv.file <- file.choose()

library(MASS)
library(nnet)
csv.file <- normalizePath(csv.file, mustWork = TRUE)
players <- read.csv(csv.file)
stopifnot(all(c("training_load", "position", "team", "minutes_played",
                "age", "bmi", "prev_injuries") %in% names(players)))

# Save copies in the project's outputs folder (or next to the CSV).
project.dir <- dirname(csv.file)
if (basename(project.dir) == "data") {
  project.dir <- dirname(project.dir)
}
output.dir <- file.path(project.dir, "outputs")
dir.create(output.dir, showWarnings = FALSE, recursive = TRUE)
cat("Data loaded from:", csv.file, "\n")
cat("Saved outputs:", output.dir, "\n")

# Exploratory analysis
cat("\n--- EXPLORATORY ANALYSIS ---\n")
print(dim(players))
print(summary(players))
print(colSums(is.na(players)))
players$load <- ordered(players$training_load, levels = 1:5)
players$position <- relevel(factor(players$position), ref = "DEF")
players$team <- relevel(factor(players$team), ref = "Ashford United")
print(table(players$load))
print(table(players$position))
print(table(players$team))
print(prop.table(table(players$position, players$load), 1))

# Centre and scale continuous variables to aid interpretation.
players$minutes_k <- (players$minutes_played - 2500)/1000
players$age5 <- (players$age - 25)/5
players$bmi2 <- (players$bmi - 23.5)/2
players$quartile <- cut(players$minutes_played,
                        breaks = quantile(players$minutes_played),
                        include.lowest = TRUE, labels = paste0("Q", 1:4))
print(prop.table(table(players$quartile, players$load), 1))
print(prop.table(table(players$team, players$load), 1))

# Joint EDA: high training load by position AND playing-time quartile.
players$high_load <- as.integer(players$training_load >= 4)
joint.n <- table(players$position, players$quartile)
joint.prop <- tapply(players$high_load,
                     list(players$position, players$quartile), mean)
cat("\nJoint subgroup sizes (position by playing-time quartile):\n")
print(joint.n)
cat("High-load proportions in the same subgroups:\n")
print(round(joint.prop, 3))
cat("Unadjusted high-load proportions by club:\n")
print(round(tapply(players$high_load, players$team, mean), 3))

# Exploratory figure: draw once to PDF and again to the Plots panel.
plot.distribution <- function() {
  old.par <- par(no.readonly = TRUE)
  on.exit(par(old.par))
  par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
  barplot(table(players$load),
          xlab = "Training load", ylab = "Players")
  barplot(t(prop.table(table(players$position, players$load), 1)),
          xlab = "Position", ylab = "Proportion",
          legend.text = 1:5, args.legend = list(cex = .7))
}

pdf(file.path(output.dir, "load_distribution.pdf"), width = 7, height = 3.6)
plot.distribution()
dev.off()
if (interactive()) plot.distribution()

# Week 9: proportional odds logistic regression.
cat("\n--- MODEL FITTING AND SELECTION ---\n")
# Include position, minutes and team as planned adjustments.
# Age, BMI and prior injuries are additional candidate predictors.
load.full <- polr(load ~ position + minutes_k + team + age5 +
                    bmi2 + prev_injuries, data = players, Hess = TRUE)
print(summary(load.full))

# Backward selection: use the LRT, removing the least significant
# optional term at each step, with a 5% significance level.
load.noage <- update(load.full, . ~ . - age5)
load.nobmi <- update(load.full, . ~ . - bmi2)
load.noprev <- update(load.full, . ~ . - prev_injuries)
print(anova(load.noage, load.full))
print(anova(load.nobmi, load.full))
print(anova(load.noprev, load.full))

# BMI has the largest p-value, so remove BMI, then re-test.
load.fit1 <- load.nobmi
load.fit2a <- update(load.fit1, . ~ . - age5)
load.fit2b <- update(load.fit1, . ~ . - prev_injuries)
print(anova(load.fit2a, load.fit1))
print(anova(load.fit2b, load.fit1))

# Remove age; test prior injuries again.
load.fit2 <- load.fit2a
load.fit3 <- update(load.fit2, . ~ . - prev_injuries)
print(anova(load.fit3, load.fit2))
load.final <- load.fit3
print(summary(load.final))

# Test the three core explanatory variables, one at a time.
# H0: dropping the tested variable does not worsen the model.
load.noteam <- update(load.final, . ~ . - team)
load.nopos <- update(load.final, . ~ . - position)
load.nomin <- update(load.final, . ~ . - minutes_k)
print(anova(load.noteam, load.final))
print(anova(load.nopos, load.final))
print(anova(load.nomin, load.final))
# Equivalent to the club likelihood-ratio test:
Lambda <- load.noteam$deviance - load.final$deviance
print(Lambda)
print(1 - pchisq(Lambda, 23))

# Check whether a quadratic term improves the playing-time effect.
load.quad <- update(load.final, . ~ . + I(minutes_k^2))
print(anova(load.final, load.quad))

# Joint EDA motivates checking a position-by-playing-time interaction.
# H0: the playing-time association is the same across positions.
load.int <- update(load.final, . ~ . + position:minutes_k)
print(anova(load.final, load.int))
# Keep the additive final model: the interaction is unsupported.

# Week 9: asymptotic confidence intervals for odds ratios.
cat("\n--- ADJUSTED ODDS RATIOS AND CONFIDENCE INTERVALS ---\n")
b <- summary(load.final)$coef[names(coef(load.final)), 1]
se <- summary(load.final)$coef[names(coef(load.final)), 2]
OR <- cbind(OR = exp(b), Lower = exp(b - 1.96*se),
            Upper = exp(b + 1.96*se))
print(round(OR, 2))
write.csv(OR, file.path(output.dir, "training_odds_ratios.csv"))
# Values shown in the report (names, not coefficient row numbers).
print(round(OR[c("minutes_k", "positionFWD", "positionMID", "positionGK",
                 "teamLongton City"), ], 2))

cat("\n--- MODEL DIAGNOSTICS ---\n")
# Check proportional odds as in the Week 9 housing example:
# compute observed cumulative probabilities and differences of logits.
# Compare marginal groups descriptively; these are not adjusted tests.
pos.pr <- prop.table(table(players$position, players$load), 1)
time.pr <- prop.table(table(players$quartile, players$load), 1)
pos.cpr <- t(apply(pos.pr, 1, cumsum))[, 1:4]
time.cpr <- t(apply(time.pr, 1, cumsum))[, 1:4]
logit <- function(x) log(x/(1-x))
print(logit(time.cpr["Q4", ]) - logit(time.cpr["Q1", ]))
print(logit(pos.cpr["FWD", ]) - logit(pos.cpr["DEF", ]))

# Compare observed category/cumulative probabilities with fitted values.
# The comparisons are grouped by position and time, as in the lectures.
load.pr <- predict(load.final, type = "probs")
print(rbind(Observed = table(players$load), Fitted = colSums(load.pr)))
load.cpr <- t(apply(load.pr, 1, cumsum))[, 1:4]
pos.fit <- aggregate(load.cpr, list(position = players$position), mean)
time.fit <- aggregate(load.cpr, list(quartile = players$quartile), mean)
print(pos.fit)
print(time.fit)
print(max(abs(pos.cpr - as.matrix(pos.fit[, -1])),
          abs(time.cpr - as.matrix(time.fit[, -1]))))
# For load 4 or 5 use one minus the cumulative probability through 3.
high.pos <- cbind(Observed = 1 - pos.cpr[, 3],
                  Fitted = 1 - pos.fit[, 4])
high.time <- cbind(Observed = 1 - time.cpr[, 3],
                   Fitted = 1 - time.fit[, 4])
print(high.pos)
print(high.time)
write.csv(high.pos, file.path(output.dir, "high_load_position.csv"))
write.csv(high.time, file.path(output.dir, "high_load_minutes.csv"))

# Figure 1: observed and fitted high-load proportions.
plot.calibration <- function() {
  old.par <- par(no.readonly = TRUE)
  on.exit(par(old.par))
  par(mfrow = c(1, 2), mar = c(3.6, 4.1, .65, .5), mgp = c(2.3, .65, 0), cex = .85)
  plot(1:4, high.pos[, 1], pch = 19, col = "#153C64",
       ylim = c(0, .6), xaxt = "n",
       xlab = "Position", ylab = "High-load proportion")
  axis(1, at = 1:4, labels = rownames(pos.cpr))
  points(1:4, high.pos[, 2], pch = 17, col = "#C06127")
  legend("topleft", c("Observed", "Fitted"),
         col = c("#153C64", "#C06127"), pch = c(19, 17),
         bty = "n", cex = .8)
  plot(1:4, high.time[, 1], pch = 19, col = "#153C64",
       ylim = c(0, .6), xaxt = "n",
       xlab = "Playing-time quartile", ylab = "High-load proportion")
  axis(1, at = 1:4, labels = rownames(time.cpr))
  points(1:4, high.time[, 2], pch = 17, col = "#C06127")
}

pdf(file.path(output.dir, "training_load_calibration.pdf"),
    width = 7.4, height = 2.10)
plot.calibration()
dev.off()
if (interactive()) plot.calibration()

# Stronger model-fit assessment: observed versus fitted cumulative
# probabilities in joint position-by-time groups and by club.
# These are descriptive checks, not a formal global goodness-of-fit test.
joint.cal <- data.frame()
club.cal <- data.frame()
for (k in 1:4) {
  observed <- as.integer(players$training_load > k)
  fitted.prob <- rowSums(load.pr[, (k+1):5, drop = FALSE])

  # The grouped observations and fitted values use identical groups.
  obs.j <- aggregate(observed,
                     list(position = players$position,
                          quartile = players$quartile), mean)
  fit.j <- aggregate(fitted.prob,
                     list(position = players$position,
                          quartile = players$quartile), mean)
  n.j <- aggregate(rep(1, nrow(players)),
                   list(position = players$position,
                        quartile = players$quartile), sum)
  joint.cal <- rbind(joint.cal,
    data.frame(position = obs.j$position, quartile = obs.j$quartile,
               n = n.j$x, threshold = k, observed = obs.j$x,
               fitted = fit.j$x, abs_difference = abs(obs.j$x - fit.j$x)))

  obs.c <- aggregate(observed, list(team = players$team), mean)
  fit.c <- aggregate(fitted.prob, list(team = players$team), mean)
  n.c <- aggregate(rep(1, nrow(players)), list(team = players$team), sum)
  club.cal <- rbind(club.cal,
    data.frame(team = obs.c$team, n = n.c$x, threshold = k,
               observed = obs.c$x, fitted = fit.c$x,
               abs_difference = abs(obs.c$x - fit.c$x)))
}
joint.high <- subset(joint.cal, threshold == 3)
cat("\n--- JOINT AND CLUB CALIBRATION ---\n")
print(joint.high)
print(max(joint.cal$abs_difference[joint.cal$n >= 20]))
print(max(joint.cal$abs_difference[joint.cal$n < 20]))
print(club.cal[which.max(club.cal$abs_difference), ])
write.csv(joint.cal, file.path(output.dir, "joint_calibration.csv"),
          row.names = FALSE)
write.csv(joint.high, file.path(output.dir, "joint_high_load.csv"),
          row.names = FALSE)
write.csv(club.cal, file.path(output.dir, "club_calibration.csv"),
          row.names = FALSE)

# Week 9: supplementary ordinal versus nominal comparison.
# Both models use the same response and player predictors. Do not include
# club in this comparison: some clubs have no observations at rare scores.
# AIC compares the non-nested models; this is not a formal GOF test.
load.player <- polr(load ~ position + minutes_k, data = players, Hess = TRUE)
load.nominal <- multinom(load ~ position + minutes_k, data = players,
                         trace = FALSE, maxit = 1000)
cat("\n--- WEEK 9 MULTINOMIAL COMPARISON (PLAYER PREDICTORS ONLY) ---\n")
print(AIC(load.player, load.nominal))
print(load.nominal$convergence)
nominal.profiles <- expand.grid(position = levels(players$position),
                                minutes_k = c(-1, 1))
nominal.pr <- predict(load.nominal, newdata = nominal.profiles, type = "probs")
nominal.cpr <- t(apply(nominal.pr, 1, cumsum))[, 1:4]
# Model-based cumulative-logit differences: 3500 versus 1500 minutes.
print(round(logit(nominal.cpr[5:8, ]) - logit(nominal.cpr[1:4, ]), 3))

# Joint figure: observed/fitted high loads and sample sizes.
# Four panels in the report PDF, two by two in the RStudio Plots pane.
plot.joint <- function(layout = c(1, 4)) {
  old.par <- par(no.readonly = TRUE)
  on.exit(par(old.par))
  par(mfrow = layout, mar = c(3.8, 3.2, 1.8, .5),
      mgp = c(1.9, .5, 0), cex = .85)
  for (p in levels(players$position)) {
    g <- subset(joint.high, position == p)
    g <- g[order(g$quartile), ]
    plot(1:4, g$observed, type = "b", pch = 19, col = "#153C64",
         ylim = c(0, 1.04), xaxt = "n", xlab = "Quartile / n",
         ylab = "High-load proportion", main = p)
    axis(1, at = 1:4, labels = paste(g$quartile, g$n, sep = "\n"),
         cex.axis = .8)
    lines(1:4, g$fitted, type = "b", pch = 17, lty = 2, col = "#C06127")
    if (p == "DEF") {
      legend("topleft", c("Observed", "Fitted"), bty = "n", cex = .7,
             col = c("#153C64", "#C06127"), pch = c(19, 17), lty = c(1, 2))
    }
  }
}
pdf(file.path(output.dir, "joint_training_load.pdf"), width = 7.6, height = 2.3)
plot.joint()
dev.off()
if (interactive()) plot.joint(c(2, 2))

cat("\n--- FITTED CATEGORY PROBABILITIES ---\n")
# Week 9: fitted category probabilities for illustrative player profiles.
new.players <- data.frame(position = c("DEF", "DEF"), minutes_k = c(0, 0),
                          team = c("Ashford United", "Longton City"))
new.pr <- predict(load.final, new.players, type = "probs")
print(cbind(new.players, round(new.pr, 3),
            High = round(rowSums(new.pr[, 4:5]), 3)))
print(sessionInfo())

cat("\nAnalysis complete. Files saved in:", output.dir, "\n")
if (interactive()) {
  cat("Use the back/forward arrows in the RStudio Plots pane to review all figures.\n")
}
