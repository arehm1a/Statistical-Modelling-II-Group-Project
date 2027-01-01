# MTH6134 group analysis: player training load
# Week 9: proportional odds; Week 3: nested likelihood-ratio tests
# Open this script in RStudio, click Source then select league_players.csv
# It displays tables in the Console and figures in the Plots panel.

# Select the dataset using R's file-selection window.
cat("Please select league_players.csv.\n")
csv.file <- file.choose()

library(MASS)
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
  cat("Use the back/forward arrows in the RStudio Plots pane to review both figures.\n")
}
