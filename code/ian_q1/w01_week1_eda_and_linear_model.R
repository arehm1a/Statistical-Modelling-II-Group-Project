# =============================================================================
# w01_week1_eda_and_linear_model.R - Q1, week 1 method           OWNER: Ian (B)
# Week 1: normal linear regression (Data Brief lab week 2).
# Purpose: describe the data, classify the variables, then show why a normal
# linear model is not suitable for the binary injury outcome.
# =============================================================================
source("code/ian_q1/w00_setup.R")

# ---- 1. Data description and variable types -----------------------------------
str(q1[, c("team", "position", "age", "minutes_played", "training_load",
           "prev_injuries", "bmi", "injured")])
cat("\nPlayers:", nrow(q1), " Clubs:", nlevels(q1$team),
    " Missing values:", sum(is.na(q1)), "\n")
summary(q1[, c("age", "minutes_played", "training_load", "prev_injuries", "bmi")])
# Variable types (for the report):
#   injured        - binary RESPONSE (0/1)
#   age, bmi       - continuous
#   minutes_played - continuous (playing time / exposure)
#   training_load  - ordinal score 1-5 (treated as numeric; checked in week 3)
#   prev_injuries  - count 0-4
#   position, team - categorical (team = grouping factor, week 10)
cat("\nOverall injury rate:", round(mean(q1$injured), 3), "\n")

# ---- 2. Injury rate by each characteristic --------------------------------------
rate_n <- function(x) data.frame(rate = round(tapply(q1$injured, x, mean), 3),
                                 n = as.vector(table(x)))
for (v in c("position", "training_load", "prev_injuries", "age_band")) {
  cat("\nInjury rate by", v, "\n"); print(rate_n(q1[[v]]))
}

# The key exploratory table for Q1: does the load-injury association change with age?
cat("\nInjury rate (%) by age band (rows) and load (columns), with counts\n")
print(round(100 * with(q1, tapply(injured, list(age_band, high_load), mean))))
print(with(q1, table(age_band, high_load)))

# ---- 3. Exploratory plots -------------------------------------------------------
save_wk("w01_eda", {
  par(mfrow = c(2, 2))
  barplot(tapply(q1$injured, q1$prev_injuries, mean), col = "grey70",
          xlab = "Previous injuries", ylab = "Proportion injured",
          main = "Injury rate by previous injuries")
  barplot(tapply(q1$injured, q1$training_load, mean), col = "grey70",
          xlab = "Training load", ylab = "Proportion injured",
          main = "Injury rate by training load")
  boxplot(age ~ injured_f, data = q1, xlab = "Injured", ylab = "Age",
          main = "Age by injury status")
  # Interaction plot (week 1): non-parallel lines hint at an interaction
  with(q1, interaction.plot(training_load, age_28, injured, xlab = "Training load",
                            ylab = "Proportion injured", trace.label = "Age",
                            main = "Training load x age"))
})

# ---- 4. Normal linear model for the binary response ------------------------------
lpm <- lm(injured ~ age + training_load + prev_injuries + minutes_played + bmi + position,
          data = q1)
summary(lpm)
anova(lpm)   # sequential F-tests

# Problem 1: fitted "probabilities" are not constrained to [0, 1]
cat("\nRange of fitted values:", round(range(fitted(lpm)), 3), "\n")
cat("Fitted values below 0:", sum(fitted(lpm) < 0), " above 1:", sum(fitted(lpm) > 1), "\n")

# Problem 2: residuals of a 0/1 response lie on two lines and their variance
# p(1 - p) changes with the mean, so constant variance and normality both fail
save_wk("w01_linear_model_diagnostics", width = 1400, height = 700, {
  par(mfrow = c(1, 2))
  plot(fitted(lpm), rstudent(lpm), xlab = "Fitted values", ylab = "Studentised residuals",
       main = "Residuals vs fitted (linear model)")
  abline(h = 0, lty = 2)
  qqnorm(rstudent(lpm), main = "Normal QQ-plot (linear model)"); qqline(rstudent(lpm))
})

# Conclusion: the normal linear model is unsuitable for a binary response
# (invalid fitted values, non-constant variance, non-normal residuals), which
# motivates a GLM with a binomial response (week 2).
