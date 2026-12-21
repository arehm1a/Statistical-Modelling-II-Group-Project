# =============================================================================
# w00_setup.R - setup for the Q1 week-by-week analysis          OWNER: Ian (B)
#
# Q1: Which player characteristics are associated with injury risk, and does
#     the association between training load and injury depend on age?
#
# The weekly scripts (w01_..., w02_..., ...) work through Q1 using the method
# from each week's lecture, following the Data Brief's suggested weekly
# activities. They build on the shared Q1 spec (code/q1/q1_00_model_spec.R),
# so they use the same data and the same final model as the main Q1 scripts.
#
# HOW TO RUN: open the project root (the folder containing data/ and code/) and
# run any weekly script, e.g. source("code/ian_q1/w04_week4_interactions_and_fit.R").
# Figures are saved to outputs/ian_q1/.
# =============================================================================
source("code/q1/q1_00_model_spec.R")

wk_out <- "outputs/ian_q1"
dir.create(wk_out, showWarnings = FALSE, recursive = TRUE)

# ---- Derived variables used in tables and plots -------------------------------
q1$injured_f <- factor(q1$injured, levels = c(0, 1), labels = c("No", "Yes"))
q1$high_load <- factor(ifelse(q1$training_load >= 4, "High", "Low"), levels = c("Low", "High"))
q1$age_band  <- cut(q1$age, breaks = c(16, 22, 26, 30, 37),
                    labels = c("17-22", "23-26", "27-30", "31-36"))   # same bands as q1_01
q1$age_28    <- factor(ifelse(q1$age >= 28, "28+", "Under28"), levels = c("Under28", "28+"))
q1$prev_band <- cut(q1$prev_injuries, breaks = c(-1, 0, 1, 4), labels = c("0", "1", "2+"))

# The weekly scripts use age and training load on their ORIGINAL scales, so
# effects read directly in years and load points. This is the same model as
# the spec's centred f_final (age_c * load_c), just reparametrised:
f_final_raw <- injured ~ age * training_load + prev_injuries
m_final_raw <- glm(f_final_raw, family = binomial, data = q1)
stopifnot(isTRUE(all.equal(as.numeric(logLik(m_final_raw)), as.numeric(logLik(m_final)))))

# ---- Helper functions ------------------------------------------------------------

# Save a base-R figure to outputs/ian_q1/<name>.png
save_wk <- function(name, expr, width = 1400, height = 1000) {
  png(file.path(wk_out, paste0(name, ".png")), width = width, height = height, res = 150)
  on.exit(dev.off())
  expr
}

# Likelihood-ratio test between two nested GLMs
lrt <- function(small, big) {
  stat <- deviance(small) - deviance(big)
  df   <- df.residual(small) - df.residual(big)
  c(LR = stat, df = df, p_value = pchisq(stat, df, lower.tail = FALSE))
}

# Binned residuals for binary data (week 4: raw binary residuals are
# uninformative, so group by fitted value and compare the mean residual in each
# bin with +/- 2 standard errors)
binned_residuals <- function(fit, n_bins = 20) {
  p   <- fitted(fit); y <- fit$y
  bin <- cut(rank(p, ties.method = "first"), breaks = n_bins, labels = FALSE)
  out <- data.frame(mean_fitted = tapply(p, bin, mean),
                    mean_resid  = tapply(y - p, bin, mean),
                    n           = as.vector(table(bin)))
  out$se2 <- 2 * sqrt(out$mean_fitted * (1 - out$mean_fitted) / out$n)
  out
}

# Observed vs expected counts in g groups of fitted probability (the table
# behind the spec's hl_test(), which gives the test statistic and p-value)
hl_table <- function(fit, g = 10) {
  p   <- fitted(fit); y <- fit$y
  grp <- cut(p, breaks = unique(quantile(p, 0:g / g)), include.lowest = TRUE)
  data.frame(n = as.vector(table(grp)), observed = as.vector(tapply(y, grp, sum)),
             expected = round(as.vector(tapply(p, grp, sum)), 2))
}

cat("Weekly setup done: final model refitted on the original scale.\n")
