# =============================================================================
# w03_glm_framework.R - Data Brief week 3: which variables are natural responses,
# what kind of outcome each is, and which GLM (distribution + link) fits it.
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)

responses <- data.frame(
  response     = c("injured", "prev_injuries", "training_load", "minutes_played",
                   "goals_scored / goals_conceded", "result (L/D/W)"),
  type         = c("binary", "count (0-4)", "ordinal (5 levels)", "continuous",
                   "counts", "ordinal (3 levels)"),
  distribution = c("Bernoulli / binomial", "Poisson (check overdispersion)",
                   "multinomial (cumulative logit)", "normal", "Poisson", "multinomial (cumulative logit)"),
  link         = c("logit", "log", "cumulative logit", "identity", "log", "cumulative logit"),
  module_week  = c("3-4", "5", "9", "1", "5 (6&8 for tables)", "9"),
  explanatory  = c("age, training_load, prev_injuries, position, bmi, minutes; team = grouping",
                   "age, position, bmi, training_load", "position, minutes, age; team = grouping",
                   "position, training_load", "home_away, opponent_rank; opponent = pairing",
                   "home_away, opponent_rank"))
responses
write.csv(responses, file.path(out, "w03_response_types.csv"), row.names = FALSE)

# Mean-variance check: the variance function decides the distribution (V(mu) = mu for Poisson)
c(mean = mean(players$prev_injuries), var = var(players$prev_injuries))
aggregate(cbind(goals_scored, goals_conceded) ~ home_away, data = matches,
          FUN = function(x) round(c(mean = mean(x), var = var(x)), 2))

# Binary response: proportion scale is (0,1), variance pi(1-pi) depends on the mean,
# so a normal linear model is unsuitable; the logit link keeps fitted values in (0,1).
mean(players$injured)

# Canonical-link check via the null GLMs (intercept = link(mean))
coef(glm(injured ~ 1, family = binomial, data = players))      # = qlogis(mean(injured))
qlogis(mean(players$injured))
coef(glm(goals_scored ~ 1, family = poisson, data = matches))  # = log(mean(goals_scored))
log(mean(matches$goals_scored))
