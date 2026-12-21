# =============================================================================
# w02_week2_glm_setup.R - Q1, week 2 method                      OWNER: Ian (B)
# Week 2: introduction to GLMs (Data Brief lab week 3).
# Purpose: specify the GLM for injury, compare link functions, and check how R
# fits the model by coding IWLS by hand.
# =============================================================================
source("code/ian_q1/w00_setup.R")

# ---- 1. The three GLM components for injury -------------------------------------
# Random component : injured_i ~ Bernoulli(pi_i)
# Systematic part  : eta_i = x_i' beta
# Link             : g(pi_i) = log(pi_i / (1 - pi_i))   (canonical logit link)
# Variance function: V(mu) = mu (1 - mu), dispersion phi = 1
form <- injured ~ age + training_load + prev_injuries + minutes_played + bmi + position

# ---- 2. Compare link functions ---------------------------------------------------
links <- c("logit", "probit", "cloglog")
link_fits <- lapply(links, function(l) glm(form, family = binomial(link = l), data = q1))
print(data.frame(link = links, deviance = sapply(link_fits, deviance),
                 AIC = sapply(link_fits, AIC)))
# The links fit almost equally well, so we use the canonical logit link:
# its coefficients are log odds ratios, the easiest scale to explain.

# ---- 3. IWLS by hand, checked against glm() --------------------------------------
X <- model.matrix(form, data = q1)
y <- q1$injured

iwls_logistic <- function(X, y, tol = 1e-10, max_iter = 50) {
  mu  <- (y + 0.5) / 2                 # starting values inside (0, 1)
  eta <- log(mu / (1 - mu))
  beta_old <- rep(0, ncol(X))
  for (i in seq_len(max_iter)) {
    w    <- mu * (1 - mu)              # weights V(mu) / phi for the canonical link
    z    <- eta + (y - mu) / w         # working response
    beta <- solve(t(X) %*% (w * X), t(X) %*% (w * z))
    eta  <- as.vector(X %*% beta)
    mu   <- 1 / (1 + exp(-eta))
    if (max(abs(beta - beta_old)) < tol) break
    beta_old <- beta
  }
  w <- mu * (1 - mu)
  list(beta = as.vector(beta), se = sqrt(diag(solve(t(X) %*% (w * X)))), iterations = i)
}

by_hand <- iwls_logistic(X, y)
fit_glm <- glm(form, family = binomial, data = q1)
print(data.frame(term = colnames(X),
                 iwls_beta = round(by_hand$beta, 5), glm_beta = round(coef(fit_glm), 5),
                 iwls_se = round(by_hand$se, 5), glm_se = round(sqrt(diag(vcov(fit_glm))), 5)))
cat("IWLS iterations:", by_hand$iterations,
    " | glm Fisher scoring iterations:", fit_glm$iter, "\n")
stopifnot(isTRUE(all.equal(by_hand$beta, unname(coef(fit_glm)), tolerance = 1e-6)))

# ---- 4. Fitted probabilities are now valid ---------------------------------------
cat("Range of fitted probabilities:", round(range(fitted(fit_glm)), 3), "\n")
