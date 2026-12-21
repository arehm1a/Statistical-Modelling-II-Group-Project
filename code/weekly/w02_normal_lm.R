# =============================================================================
# w02_normal_lm.R - Data Brief week 2: explore both datasets, classify variables,
# fit a normal linear model to a continuous outcome (Week 2 practical style).
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)

# ---- 1. Read in and summarise -------------------------------------------------------
str(players); summary(players)
str(matches); summary(matches)

# ---- 2. Variable types ----------------------------------------------------------------
var_types <- data.frame(
  variable = c("team", "position", "age", "minutes_played", "training_load", "prev_injuries",
               "bmi", "injured", "home_away", "goals_scored", "goals_conceded", "opponent_rank"),
  dataset  = c(rep("players", 8), rep("matches", 4)),
  type     = c("categorical (24 clubs; grouping factor)", "categorical (4 levels)",
               "continuous", "continuous, bounded above", "ordinal (1-5)", "count (0-4)",
               "continuous", "binary", "binary", "count", "count", "discrete (1-24, rank)"))
var_types
write.csv(var_types, file.path(out, "w02_variable_types.csv"), row.names = FALSE)

# ---- 3. Plots -------------------------------------------------------------------------------
save_png("weekly/w02_players_overview", {
  par(mfrow = c(2, 3))
  hist(players$age, main = "Age", xlab = "Years")
  hist(players$minutes_played, main = "Minutes played", xlab = "Minutes")
  hist(players$bmi, main = "BMI", xlab = "BMI")
  barplot(table(players$training_load), main = "Training load", xlab = "Level")
  barplot(table(players$prev_injuries), main = "Previous injuries", xlab = "Number")
  boxplot(minutes_played ~ position, data = players, main = "Minutes by position", xlab = "")
})

# ---- 4. Normal linear model for a continuous outcome: minutes played ----------------------
# Is a linear model suitable? Minutes is continuous but capped (players at the maximum).
table(players$minutes_played == max(players$minutes_played))
lm_full <- lm(minutes_played ~ position + training_load + age + bmi + prev_injuries, data = players)
summary(lm_full)
anova(lm_full)                                     # sequential F tests
drop1(lm_full, test = "F")                         # each term given the others
lm_int <- lm(minutes_played ~ position * training_load, data = players)
lm_add <- lm(minutes_played ~ position + training_load, data = players)
anova(lm_add, lm_int)                              # is the slope of load different by position?
summary(lm_add)

# Diagnostics (Week 2 practical): studentised residuals vs fitted, QQ, Cook's distance 8/(n-2p)
n <- nrow(players); p <- length(coef(lm_add))
save_png("weekly/w02_lm_diagnostics", {
  par(mfrow = c(1, 3))
  plot(fitted(lm_add), rstudent(lm_add), xlab = "Fitted values",
       ylab = "Studentised residuals", main = "Residuals vs fitted"); abline(h = 0, lwd = 2)
  qqnorm(rstudent(lm_add), main = "Normal QQ"); qqline(rstudent(lm_add), lwd = 2)
  plot(cooks.distance(lm_add), type = "h", ylab = "Cook's distance", main = "Influence")
  abline(h = 8 / (n - 2 * p), lty = 2)
})
sum(cooks.distance(lm_add) > 8 / (n - 2 * p))      # how many above the threshold?

# Confidence vs prediction interval for a typical midfielder at load 3
nd <- data.frame(position = factor("MID", levels = levels(players$position)), training_load = 3)
predict(lm_add, nd, interval = "confidence"); predict(lm_add, nd, interval = "prediction")

# NOTE: minutes is mainly a by-product of position (and associated with load). A normal
# model is fine here but adds little GLM content, so minutes was not chosen as a report question.
