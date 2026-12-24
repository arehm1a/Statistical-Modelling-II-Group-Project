# =============================================================================
# q1_06_report_numbers.R - Q1 sensitivity checks and report numbers  OWNER: Mahin (A)
# Goal: produce every remaining number quoted in the Q1 report text, so that nothing
#       in reports/sections/q1.Rmd is typed by hand.
# Output: outputs/q1/eda_age_load_table.csv, eda_prev_injuries.csv,
#         sensitivity.csv, fit_groups.csv, key_numbers.csv
# =============================================================================
source("code/q1/q1_00_model_spec.R")

# ---- 1. Injury rate by age group and training load (report Table 1) --------------
age_group  <- cut(q1$age, c(16, 22, 26, 30, 36), labels = c("17-22", "23-26", "27-30", "31-36"))
load_group <- cut(q1$training_load, c(0, 2, 3, 5), labels = c("low", "medium", "high"))
rate <- 100 * tapply(q1$injured, list(age_group, load_group), mean)
n    <- table(age_group, load_group)
eda  <- data.frame(age = rownames(rate), rate_ = round(rate, 1), n_ = as.data.frame.matrix(n))
names(eda) <- c("age", paste0("rate_", colnames(rate)), paste0("n_", colnames(n)))
print(eda)
write.csv(eda, file.path(q1_out, "eda_age_load_table.csv"), row.names = FALSE)

prev <- data.frame(prev_injuries = 0:4, n = as.vector(table(q1$prev_injuries)),
                   rate = round(100 * as.vector(tapply(q1$injured, q1$prev_injuries, mean)), 1))
print(prev)
write.csv(prev, file.path(q1_out, "eda_prev_injuries.csv"), row.names = FALSE)

# ---- 2. Does the age by load interaction survive in subsets of the data? ----------
refit <- function(keep) {
  d    <- q1[keep, ]
  fit  <- glm(f_final, family = binomial, data = d)
  main <- glm(f_main,  family = binomial, data = d)
  a    <- anova(main, fit, test = "Chisq")
  data.frame(n = nrow(d), interaction = coef(fit)[["age_c:load_c"]],
             LRT = a$Deviance[2], p = a$`Pr(>Chi)`[2], HL_p = hl_test(fit)[["p"]])
}
cooks   <- cooks.distance(m_final)
subsets <- list("All players"                    = rep(TRUE, nrow(q1)),
                "Outfield players only"          = q1$gk == 0,
                "Training loads 2 to 4 only"     = q1$training_load %in% 2:4,
                "Without 5 most influential"     = rank(-cooks) > 5)
sens <- do.call(rbind, lapply(names(subsets), function(s) data.frame(subset = s, refit(subsets[[s]]))))
print(sens)
write.csv(sens, file.path(q1_out, "sensitivity.csv"), row.names = FALSE)

# ---- 3. Hosmer-Lemeshow for several numbers of groups -------------------------------
hl <- do.call(rbind, lapply(c(8, 10, 12, 15), function(g) data.frame(groups = g, t(hl_test(m_final, g = g)))))
print(hl)
write.csv(hl, file.path(q1_out, "fit_groups.csv"), row.names = FALSE)

# ---- 4. Binned residuals: how many bins fall outside the limits, and why ------------
# In a bin where nobody was injured the residuals barely vary, so the +/- 2 SE limits
# collapse to almost zero and the bin falls "outside" whatever the fit is like.
br <- as.data.frame(arm::binned.resids(fitted(m_final), residuals(m_final, type = "response"))$binned)
br$outside  <- abs(br$ybar) > br[["2se"]]
br$injuries <- round((br$xbar + br$ybar) * br$n)
print(round(br[br$outside, ], 3))
br_real <- br[br$outside & br$injuries > 0, ]
br_max  <- br_real[which.max(abs(br_real$ybar)), ]          # largest departure in a bin with injuries

# ---- 5. Single numbers quoted in the text ------------------------------------------
lrt_p <- function(small, big) { a <- anova(small, big, test = "Chisq")
  c(LRT = a$Deviance[2], df = a$Df[2], p = a$`Pr(>Chi)`[2]) }
start    <- fit_q1(injured ~ age_c * load_c + prev_injuries + position + bmi + mins1000)
joint    <- lrt_p(m_final, start)                                   # three removed terms together
load_cat <- lrt_p(m_final, fit_q1(injured ~ age_c * factor(training_load) + prev_injuries))
gk_age   <- lrt_p(m_final, fit_q1(f_gk_sens))                       # goalkeeper and goalkeeper x age
aic <- sapply(c("logit", "probit", "cloglog"),
              function(l) AIC(glm(f_final, family = binomial(link = l), data = q1)))
club  <- glmer(update(f_final, . ~ . + (1 | team)), family = binomial, data = q1)  # singular: variance 0
key <- c(n = nrow(q1), clubs = nlevels(factor(q1$team)), injured = sum(q1$injured), n_gk = sum(q1$gk),
         joint_LRT = joint[["LRT"]], joint_df = joint[["df"]], joint_p = joint[["p"]],
         loadcat_LRT = load_cat[["LRT"]], loadcat_df = load_cat[["df"]], loadcat_p = load_cat[["p"]],
         gk_LRT = gk_age[["LRT"]], gk_df = gk_age[["df"]], gk_p = gk_age[["p"]],
         aic_logit = aic[["logit"]], aic_probit = aic[["probit"]], aic_cloglog = aic[["cloglog"]],
         bins = nrow(br), bins_out = sum(br$outside), bins_out_none = sum(br$outside & br$injuries == 0),
         bin_fitted = br_max$xbar, bin_observed = br_max$xbar + br_max$ybar,
         auc = auc(m_final),
         club_variance = as.numeric(VarCorr(club)$team))
print(round(key, 4))
write.csv(data.frame(name = names(key), value = key), file.path(q1_out, "key_numbers.csv"), row.names = FALSE)
