# =============================================================================
# w05_week5_exposure.R - Q1, week 5 method                       OWNER: Ian (B)
# Week 5: Poisson models, offsets and rate ratios (Data Brief lab week 6).
# Purpose: is injury risk simply a matter of exposure (time on the pitch)?
#
# Week 5 models exposure with an offset. For a binary outcome the complementary
# log-log link gives the same structure: if injuries occur at a constant rate
# per minute, P(injured) = 1 - exp(-rate * minutes), so
#   cloglog(P) = log(rate) + 1 * log(minutes)
# i.e. log(minutes) enters as an offset (coefficient fixed at 1). We test it.
# =============================================================================
source("code/ian_q1/w00_setup.R")

q1$log_mins <- log(q1$minutes_played)
cll <- binomial(link = "cloglog")

m_offset <- glm(injured ~ age * training_load + prev_injuries + offset(log_mins),
                family = cll, data = q1)                   # exposure coefficient = 1
m_free   <- glm(injured ~ age * training_load + prev_injuries + log_mins,
                family = cll, data = q1)                   # coefficient estimated
m_none   <- glm(injured ~ age * training_load + prev_injuries,
                family = cll, data = q1)                   # coefficient = 0

summary(m_free)
est <- coef(m_free)["log_mins"]
ci  <- confint.default(m_free)["log_mins", ]
cat("Coefficient of log(minutes):", round(est, 3), " 95% CI:", round(ci, 3), "\n")
cat("Is 1 (proportional exposure) inside the CI?", ci[1] <= 1 & ci[2] >= 1, "\n")
cat("Is 0 (no exposure association) inside the CI?", ci[1] <= 0 & ci[2] >= 0, "\n")

# Both restricted models are nested in m_free (coefficient fixed at 1 or 0),
# so each is a 1-df LRT
cat("\nLRT offset (beta = 1) vs free:\n");           print(lrt(m_offset, m_free))
cat("\nLRT no exposure (beta = 0) vs free:\n");      print(lrt(m_none, m_free))
print(data.frame(model = c("offset (beta = 1)", "free beta", "no exposure (beta = 0)"),
                 AIC = c(AIC(m_offset), AIC(m_free), AIC(m_none))))

# The key coefficients barely change between the logit and cloglog links,
# which supports the logit model used elsewhere
print(round(cbind(logit = coef(m_final_raw), cloglog = coef(m_none)), 4))

# Conclusion: injury risk does not scale with minutes played. More time on the
# pitch is not associated with higher injury risk once age, training load and
# injury history are accounted for.
