# =============================================================================
# q1_02_model_selection.R - Q1 model choice and selection      OWNER: Mahin (A)
# Goal: a defensible, documented path to the final model f_final.
# RULE: likelihood ratio tests (LRT) at the 5% level decide every step.
#       AIC is reported as a cross-check only.
# Output: outputs/q1/selection_steps.csv (report table), model_selection.csv,
#         selection_addback.csv
# =============================================================================
source("code/q1/q1_00_model_spec.R")

# ---- 1. Why a binomial GLM with logit link -----------------------------------
# Binary response. Links compared on the final model: the AICs are close, so the
# logit is used because its coefficients are log odds ratios.
round(sapply(c("logit", "probit", "cloglog"),
             function(l) AIC(glm(f_final, family = binomial(link = l), data = q1))), 1)

# ---- 2. Backward elimination -------------------------------------------------
# Start: all six characteristics plus the age x load interaction named in the
# question. At each step test every term that hierarchy allows us to remove
# (H0: the simpler model is adequate) and drop the one with the largest p-value
# above 0.05. Age and load stay as main effects while their interaction is kept.
labels <- c("age_c:load_c" = "Age by training load interaction",
            prev_injuries = "Previous injuries", position = "Position",
            bmi = "Body mass index", mins1000 = "Minutes played")
f_start <- injured ~ age_c * load_c + prev_injuries + position + bmi + mins1000
m <- fit_q1(f_start); f <- f_start; steps <- NULL; k <- 0
add_row <- function(k, term, d, decision)
  data.frame(step = k, term = labels[[term]], LRT = round(d[term, "LRT"], 2),
             df = d[term, "Df"], p = signif(d[term, "Pr(>Chi)"], 2), decision = decision,
             AIC_without = round(d[term, "AIC"], 1))
repeat {
  k <- k + 1
  d <- drop1(m, test = "Chisq"); print(d)
  worst <- rownames(d)[which.max(d$`Pr(>Chi)`)]
  if (d[worst, "Pr(>Chi)"] < 0.05) break
  steps <- rbind(steps, add_row(k, worst, d, "Removed"))
  f <- update(f, as.formula(paste(". ~ . -", worst))); m <- fit_q1(f)
}
for (term in rownames(d)[-1]) steps <- rbind(steps, add_row(k, term, d, "Kept"))
steps
stopifnot(isTRUE(all.equal(deviance(m), deviance(m_final))))  # we end at the shared final model
write.csv(steps, file.path(q1_out, "selection_steps.csv"), row.names = FALSE)

# Joint test of the three removed characteristics
joint <- anova(m_final, fit_q1(f_start), test = "Chisq"); joint

# ---- 3. Did we miss anything? Add terms back to the final model ----------------
# Exploratory checks, not part of the selection rule (several tests are run here).
adds <- c("I(age_c^2)", "I(load_c^2)", "age_c:prev_injuries", "load_c:prev_injuries",
          "position*age_c", "position*load_c", "bmi*age_c", "mins1000*load_c", "gk*age_c")
addback <- do.call(rbind, lapply(adds, function(t) {
  a <- anova(m_final, fit_q1(update(f_final, as.formula(paste(". ~ . +", t)))), test = "Chisq")
  data.frame(added = t, LRT = round(a$Deviance[2], 2), df = a$Df[2], p = signif(a$`Pr(>Chi)`[2], 2))
}))
addback                       # only goalkeeper x age is below 0.05: see q1_04 (sensitivity)
write.csv(addback, file.path(q1_out, "selection_addback.csv"), row.names = FALSE)

# Training load and previous injuries as numbers rather than categories
anova(m_final, fit_q1(injured ~ age_c * factor(training_load) + prev_injuries), test = "Chisq")
anova(m_final, fit_q1(injured ~ age_c * load_c + factor(prev_injuries)), test = "Chisq")

# ---- 4. Final model and summary of the candidate models ------------------------
summary(m_final)
cand <- list("All six characteristics, no interaction" = f_full_main,
             "Age, load, previous injuries"            = f_main,
             "Final: with age by load interaction"     = f_final,
             "Sensitivity: goalkeeper by age added"    = f_gk_sens)
sel <- do.call(rbind, lapply(names(cand), function(n) { fit <- fit_q1(cand[[n]])
  data.frame(model = n, df = df.residual(fit), deviance = round(deviance(fit), 2), AIC = round(AIC(fit), 1)) }))
sel
write.csv(sel, file.path(q1_out, "model_selection.csv"), row.names = FALSE)
