# MTH6134 group analysis: player training load
# Week 9: proportional odds; Week 3: nested likelihood-ratio tests
# Run from the extracted project folder.
library(MASS)
players <- read.csv("data/league_players.csv")

# Exploratory analysis
dim(players)
summary(players)
colSums(is.na(players))
players$load <- ordered(players$training_load, levels = 1:5)
players$position <- relevel(factor(players$position), ref = "DEF")
players$team <- relevel(factor(players$team), ref = "Ashford United")
table(players$load)
table(players$position)
table(players$team)
prop.table(table(players$position, players$load), 1)

# Centre and scale continuous variables to aid interpretation.
players$minutes_k <- (players$minutes_played - 2500)/1000
players$age5 <- (players$age - 25)/5
players$bmi2 <- (players$bmi - 23.5)/2
players$quartile <- cut(players$minutes_played,
                        breaks = quantile(players$minutes_played),
                        include.lowest = TRUE, labels = paste0("Q", 1:4))
prop.table(table(players$quartile, players$load), 1)
prop.table(table(players$team, players$load), 1)

dir.create("outputs", showWarnings = FALSE)
pdf("outputs/load_distribution.pdf", width = 7, height = 3.6)
par(mfrow = c(1, 2))
barplot(table(players$load), xlab = "Training load", ylab = "Players")
barplot(t(prop.table(table(players$position, players$load), 1)),
        xlab = "Position", ylab = "Proportion", legend.text = 1:5)
dev.off()

# Week 9: proportional odds logistic regression.
# Include position, minutes and team as planned adjustments.
# Age, BMI and prior injuries are additional candidate predictors.
load.full <- polr(load ~ position + minutes_k + team + age5 +
                    bmi2 + prev_injuries, data = players, Hess = TRUE)
summary(load.full)

# Backward selection: use the LRT, removing the least significant
# optional term at each step, with a 5% significance level.
load.noage <- update(load.full, . ~ . - age5)
load.nobmi <- update(load.full, . ~ . - bmi2)
load.noprev <- update(load.full, . ~ . - prev_injuries)
anova(load.noage, load.full)
anova(load.nobmi, load.full)
anova(load.noprev, load.full)

# BMI has the largest p-value, so remove BMI, then re-test.
load.fit1 <- load.nobmi
load.fit2a <- update(load.fit1, . ~ . - age5)
load.fit2b <- update(load.fit1, . ~ . - prev_injuries)
anova(load.fit2a, load.fit1)
anova(load.fit2b, load.fit1)

# Remove age; test prior injuries again.
load.fit2 <- load.fit2a
load.fit3 <- update(load.fit2, . ~ . - prev_injuries)
anova(load.fit3, load.fit2)
load.final <- load.fit3
summary(load.final)

# Test the three core explanatory variables, one at a time.
# H0: dropping the tested variable does not worsen the model.
load.noteam <- update(load.final, . ~ . - team)
load.nopos <- update(load.final, . ~ . - position)
load.nomin <- update(load.final, . ~ . - minutes_k)
anova(load.noteam, load.final)
anova(load.nopos, load.final)
anova(load.nomin, load.final)
# Equivalent to the club likelihood-ratio test:
Lambda <- load.noteam$deviance - load.final$deviance
Lambda
1 - pchisq(Lambda, 23)

# Check whether a quadratic term improves the playing-time effect.
load.quad <- update(load.final, . ~ . + I(minutes_k^2))
anova(load.final, load.quad)

# Week 9: asymptotic confidence intervals for odds ratios.
b <- summary(load.final)$coef[names(coef(load.final)), 1]
se <- summary(load.final)$coef[names(coef(load.final)), 2]
OR <- cbind(OR = exp(b), Lower = exp(b - 1.96*se),
            Upper = exp(b + 1.96*se))
round(OR, 2)
write.csv(OR, "outputs/training_odds_ratios.csv")
# Values shown in the report (names, not coefficient row numbers).
round(OR[c("minutes_k", "positionFWD", "positionMID", "positionGK",
           "teamLongton City"), ], 2)

# Check proportional odds as in the Week 9 housing example:
# compute observed cumulative probabilities and differences of logits.
# Compare marginal groups descriptively; these are not adjusted tests.
pos.pr <- prop.table(table(players$position, players$load), 1)
time.pr <- prop.table(table(players$quartile, players$load), 1)
pos.cpr <- t(apply(pos.pr, 1, cumsum))[, 1:4]
time.cpr <- t(apply(time.pr, 1, cumsum))[, 1:4]
logit <- function(x) log(x/(1-x))
logit(time.cpr["Q4", ]) - logit(time.cpr["Q1", ])
logit(pos.cpr["FWD", ]) - logit(pos.cpr["DEF", ])

# Compare observed category/cumulative probabilities with fitted values.
# The comparisons are grouped by position and time, as in the lectures.
load.pr <- predict(load.final, type = "probs")
rbind(Observed = table(players$load), Fitted = colSums(load.pr))
load.cpr <- t(apply(load.pr, 1, cumsum))[, 1:4]
pos.fit <- aggregate(load.cpr, list(position = players$position), mean)
time.fit <- aggregate(load.cpr, list(quartile = players$quartile), mean)
pos.fit
time.fit
max(abs(pos.cpr - as.matrix(pos.fit[, -1])),
    abs(time.cpr - as.matrix(time.fit[, -1])))
# For load 4 or 5 use one minus the cumulative probability through 3.
high.pos <- cbind(Observed = 1 - pos.cpr[, 3],
                  Fitted = 1 - pos.fit[, 4])
high.time <- cbind(Observed = 1 - time.cpr[, 3],
                   Fitted = 1 - time.fit[, 4])
high.pos
high.time
write.csv(high.pos, "outputs/high_load_position.csv")
write.csv(high.time, "outputs/high_load_minutes.csv")

# Figure 1: observed and fitted high-load proportions.
pdf("outputs/training_load_calibration.pdf", width = 7.4, height = 2.10)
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
dev.off()

# Week 9: fitted category probabilities for illustrative player profiles.
new.players <- data.frame(position = c("DEF", "DEF"), minutes_k = c(0, 0),
                          team = c("Ashford United", "Longton City"))
new.pr <- predict(load.final, new.players, type = "probs")
cbind(new.players, round(new.pr, 3),
      High = round(rowSums(new.pr[, 4:5]), 3))
sessionInfo()
