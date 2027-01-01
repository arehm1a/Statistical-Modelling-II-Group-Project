# =============================================================================
# q2_extra_checks.R - Question 2: checks that support the report but are not quoted in it
# Run q2_main.R first, in the same R session, then:
#   source("code/q2_original/q2_extra_checks.R", echo = TRUE)
# Saves its results in outputs/q2/extra/. Nothing here changes the report's numbers.
#
#   A Exploratory figures        B Other models            C Position without one odds ratio
#   D Fit in more detail         E Clubs in more detail    F Ashford's squad
# =============================================================================
stopifnot(exists("m_main"), exists("clubs"), exists("residual"))        # q2_main.R has been run
q2_extra <- "outputs/q2/extra"
dir.create(q2_extra, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(q2_extra, name), row.names = FALSE)
q2_main_num <- num; num <- c()                     # keep the report's numbers separate
pos_names <- c(DEF = "Defender", MID = "Midfielder", FWD = "Forward", GK = "Goalkeeper")
m_ppo <- m_free; resid_load <- residual; score <- expected_load         # shorter names used below
contrasts(q2$team) <- contr.sum(nlevels(q2$team))

# ---- A. Exploratory figures --------------------------------------------------
# Spread and range of the numeric characteristics
eda_num <- do.call(rbind, lapply(c("minutes_played", "age", "bmi", "prev_injuries"), function(v) {
  x <- q2[[v]]
  data.frame(variable = v, mean = mean(x), sd = sd(x), min = min(x), max = max(x),
             spearman_with_load = cor(x, q2$training_load, method = "spearman"))
}))
print(eda_num, digits = 3); save_csv(eda_num, "q2_eda_numeric.csv")
med_mins <- tapply(q2$minutes_played, q2$load, median); med_mins
num[paste0("median_minutes_load", 1:5)] <- med_mins
# -> Median minutes rises at every step, from 2,341 on load 1 to 2,773 on load 5.
# Position against load: Pearson test, p-value simulated because only 20 players are on load 1
pos_table <- table(q2$position, q2$load); pos_table
set.seed(6134)
num["pos_table_p"] <- chisq.test(pos_table, simulate.p.value = TRUE, B = 9999)$p.value
# -> Loads differ by position (p = 0.04, a test that ignores the order of the loads). Goalkeepers
#    have the most players on load 4-5 (48%), but they also play the most minutes (3,335 on
#    average). Forwards play the fewest (2,108). So position and minutes have to be looked at
#    together.
# Figure: load against each characteristic, and minutes against position
blues <- c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")
pos_names <- c(DEF = "Defender", MID = "Midfielder", FWD = "Forward", GK = "Goalkeeper")
pos_label <- factor(pos_names[as.character(q2$position)], levels = pos_names)
share_plot <- function(g, title) {
  tab <- 100 * prop.table(table(q2$load, g), 2)
  barplot(tab[, ncol(tab):1], horiz = TRUE, las = 1, col = blues, border = "white",
          xlab = "Players (%)", main = title, cex.main = 1)
}
box_plot <- function(x, g, xlab, ylab, title, ...) {
  boxplot(x ~ g, col = "#9ECAE1", border = "grey30", pch = 16, cex = 0.5, main = title,
          cex.main = 1, xlab = xlab, ylab = ylab, las = 1, ...)
}
pdf(file.path(q2_extra, "q2_eda.pdf"), width = 7.5, height = 5, pointsize = 9)
layout(rbind(1:3, c(4, 4, 5), 6:8), heights = c(5, 0.7, 5))
par(mar = c(3.4, 6.2, 1.8, 0.8), mgp = c(2.2, 0.6, 0))
share_plot(pos_label, "(a) Load by position")
share_plot(q2$min_third, "(b) Load by minutes played")
par(mar = c(3.4, 4.2, 1.8, 0.8))
box_plot(q2$minutes_played / 1000, factor(q2$position, names(pos_names)), "",
         "Minutes played (thousands)", "(c) Minutes by position",
         names = c("Def", "Mid", "Fwd", "GK"))
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", paste("Load", 1:5), fill = blues, border = NA, horiz = TRUE, bty = "n")
plot.new()
par(mar = c(3.4, 4.2, 1.8, 0.8))
box_plot(q2$age, q2$load, "Training load", "Age (years)", "(d) Age by load")
box_plot(q2$bmi, q2$load, "Training load", "Body mass index", "(e) Body mass index by load")
inj_n <- table(q2$prev_injuries); print(inj_n)
inj_high <- tapply(q2$training_load >= 4, q2$prev_injuries, mean)
inj_se <- sqrt(inj_high * (1 - inj_high) / inj_n); inj_x <- as.numeric(names(inj_n))
plot(inj_x, 100 * inj_high, pch = 16, ylim = c(0, 80), xlim = c(-0.3, 4.3), cex.main = 1,
     xlab = "Previous injuries (grey: players)", ylab = "Players on load 4-5 (%)", las = 1,
     main = "(f) High load by previous injuries")
segments(inj_x, 100 * (inj_high - 1.96 * inj_se), inj_x, 100 * (inj_high + 1.96 * inj_se))
text(inj_x, 4, inj_n, col = "grey40")
dev.off()
# -> Load rises with minutes (b), and positions differ in both load (a) and minutes (c). So any
#    comparison of positions has to allow for minutes. Median age drifts up only from 24 to 26
#    across the loads (d). Body mass index and previous injuries (e, f, bars are 95% intervals)
#    show no steady pattern.
club_mins <- tapply(q2$minutes_played, q2$team, mean)
# Figure: loads at each club, and whether clubs with more minutes per player have higher loads
pdf(file.path(q2_extra, "q2_eda_clubs.pdf"), width = 7, height = 4, pointsize = 9)
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), widths = c(1.25, 1), heights = c(9, 1))
par(mar = c(3.4, 8, 1.6, 1), mgp = c(2.1, 0.6, 0))
club_tab <- 100 * prop.table(table(q2$load, q2$team), 2)[, order(club_raw)]
mids <- barplot(club_tab, horiz = TRUE, col = blues, border = "white", yaxt = "n",
                xlab = "Players (%)", main = "(a) Loads at each club", cex.main = 1)
is_ash <- colnames(club_tab) == "Ashford United"
axis(2, mids[!is_ash], colnames(club_tab)[!is_ash], las = 1, tick = FALSE, cex.axis = 0.8)
axis(2, mids[is_ash], "Ashford United", las = 1, tick = FALSE, cex.axis = 0.8, font = 2,
     col.axis = "#B2182B")
par(mar = c(3.4, 3.6, 1.6, 0.6))
is_ash <- names(club_raw) == "Ashford United"
plot(club_mins, club_raw, pch = 16, col = ifelse(is_ash, "#B2182B", "grey35"), las = 1,
     xlab = "Mean minutes per player", ylab = "Players on load 4-5 (%)",
     main = "(b) Load and minutes, by club", cex.main = 1)
text(club_mins[is_ash], club_raw[is_ash], "Ashford", pos = 1, col = "#B2182B")
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", paste("Load", 1:5), fill = blues, border = NA, horiz = TRUE, bty = "n")
dev.off()
# -> Before any adjustment, 18% to 60% of a club's players are on load 4-5. Clubs average 2,040 to
#    2,803 minutes a player, and that goes only weakly with their share on high load (Spearman
#    0.24, 24 clubs). So minutes alone does not explain the raw gap. Ashford is low on load (28%)
#    but not on minutes.


# ---- B. Other models ---------------------------------------------------------
# Does the answer depend on the rule? AIC and BIC for all 32 sets of the five characteristics
sets <- expand.grid(rep(list(c(FALSE, TRUE)), 5)); names(sets) <- names(labels)
all_sets <- do.call(rbind, lapply(seq_len(nrow(sets)), function(i) {
  v <- names(labels)[unlist(sets[i, ])]
  f <- clm(reformulate(if (length(v)) v else "1", "load"), data = q2)
  data.frame(terms = if (length(v)) paste(labels[v], collapse = " + ") else "None",
             AIC = AIC(f), BIC = BIC(f))
}))
all_sets <- all_sets[order(all_sets$AIC), ]
head(all_sets, 5); all_sets[which.min(all_sets$BIC), ]; save_csv(all_sets, "q2_all_subsets.csv")
# -> AIC: the final model is within 0.05 of the best set, which adds previous injuries. BIC,
#    which penalises extra terms more, keeps minutes only (1743.9 against 1751.5 with position).
#    So minutes is firm under every rule, and position is supported by the test and AIC but not
#    by BIC.
# Other forms of the response model: link functions, and a multinomial that ignores the order
model_forms <- rbind(
  do.call(rbind, lapply(c("logit", "probit", "cloglog", "loglog"), function(l) {
    data.frame(model = paste("Cumulative,", l), AIC = AIC(update(m_main, link = l)))
  })),
  data.frame(model = "Multinomial logit (order ignored)",
             AIC = AIC(nnet::multinom(training_load ~ position + mins1000, q2, trace = FALSE))))
print(model_forms, digits = 6); save_csv(model_forms, "q2_model_forms.csv")
# -> Logit and probit fit equally well (AIC 1716.1 and 1716.2) and the others fit worse. Ignoring
#    the order costs more terms for no gain (1723). The logit is kept because it gives odds
#    ratios.


# ---- C. Position without one odds ratio --------------------------------------
# The test again with loads 1 and 2 merged, because only 20 players are on load 1
po <- function(fit, data_label) {
  t <- nominal_test(fit)[-1, ]
  data.frame(data = data_label, term = rownames(t), LRT = t$LRT, df = t$Df, p = t[["Pr(>Chi)"]])
}
q2$load4 <- factor(pmax(q2$training_load, 2), ordered = TRUE)      # loads 1 and 2 merged
m_merge  <- clm(load4 ~ position + mins1000, data = q2)
po_merged <- rbind(po(m_main, "all"), po(m_merge, "merged")); print(po_merged, digits = 3)
save_csv(po_merged, "q2_po_tests_merged.csv")
# (b) Size: separate logistic regressions at each cut-off
cuts <- do.call(rbind, lapply(2:5, function(k) {
  g <- glm(I(training_load >= k) ~ position + mins1000, family = binomial, data = q2)
  se <- sqrt(diag(vcov(g)))
  data.frame(cut = paste0(k, "+ v lower"), term = names(coef(g))[-1], OR = exp(coef(g))[-1],
             lower = exp(coef(g) - 1.96 * se)[-1], upper = exp(coef(g) + 1.96 * se)[-1])
}))
print(cuts, digits = 2, row.names = FALSE); save_csv(cuts, "q2_po_by_cutoff.csv")
# (c) Consequence: let position have its own odds ratio at every cut-off (partial proportional
# odds) and compare the estimated chance of each load at 2,500 minutes
new <- data.frame(position = factor(levels(q2$position), levels(q2$position)), mins1000 = 2.5)
po_cons <- data.frame(position = rep(new$position, 5), load = rep(1:5, each = 4),
                      main = as.vector(100 * predict(m_main, new)$fit),
                      partial = as.vector(100 * predict(m_ppo, new)$fit))
po_cons$gap <- po_cons$partial - po_cons$main
print(po_cons, digits = 2, row.names = FALSE); save_csv(po_cons, "q2_po_consequences.csv")
# -> Freeing position does not improve AIC (1718.6 against 1716.1) or BIC, and leaves the minutes
#    odds ratio at 2.01, so the simpler model is kept. The cost shows for forwards: the freer
#    model puts 8 points more of them on load 3, 6 fewer on load 4 and 5 fewer on load 2. So the
#    forward odds ratio is an average: what sets forwards apart most is that few are on low
#    loads. All other gaps are 5 points or less.
a <- anova(clm(load ~ mins1000, data = q2), m_ppo)
num[c("pos_free_LRT", "pos_free_df", "pos_free_p")] <-
  c(a$LR.stat[2], a$df[2], a[["Pr(>Chisq)"]][2])
# Intervals for the gaps from defenders by refitting both models to 1,000 resamples of players
gaps_from_defenders <- function(fit) {             # same order as the rows of pos_models
  pr <- predict(fit, new)$fit; rownames(pr) <- levels(q2$position)
  above_low <- rowSums(pr[, 3:5]); high <- rowSums(pr[, 4:5]); others <- c("MID", "FWD", "GK")
  100 * c(above_low[others] - above_low["DEF"], high[others] - high["DEF"])
}
stopifnot(max(abs(c(gaps_from_defenders(m_main), gaps_from_defenders(m_free)) -
                    gaps$difference)) < 1e-3)
set.seed(6134)
boot_gaps <- replicate(1000, {
  d <- q2[sample.int(nrow(q2), replace = TRUE), ]
  c(gaps_from_defenders(clm(load ~ position + mins1000, data = d)),
    gaps_from_defenders(suppressWarnings(clm(load ~ mins1000, nominal = ~ position, data = d))))
})
stopifnot(!anyNA(boot_gaps))
gaps[c("boot_lower", "boot_upper")] <- t(apply(boot_gaps, 1, quantile, c(0.025, 0.975)))
print(gaps, digits = 3, row.names = FALSE); save_csv(gaps, "q2_position_by_model_resampled.csv")
# -> Resampling gives nearly the same intervals as the report.
# Is the forward odds ratio really larger at 3+ than at 4+? Ratio of the two, with its interval
b_free <- coef(m_ppo); V_free <- vcov(m_ppo)
two <- c("2|3.positionFWD", "3|4.positionFWD"); w2 <- c(-1, 1)
r_est <- sum(w2 * b_free[two]); r_se <- sqrt(drop(t(w2) %*% V_free[two, two] %*% w2))
num[c("fwd_or_ratio", "fwd_or_ratio_lo", "fwd_or_ratio_hi")] <-
  exp(r_est + c(0, -1.96, 1.96) * r_se)
num["fwd_or_ratio_p"] <- 2 * pnorm(-abs(r_est / r_se))
num[c("fwd_or_ratio", "fwd_or_ratio_lo", "fwd_or_ratio_hi", "fwd_or_ratio_p")]
# -> About 1.9 times as large at 3+ as at 4+ (1.1 to 3.4), but this was picked after seeing the
#    pattern, so it is only a sign that the gap shrinks.

# ---- D. Fit in more detail ---------------------------------------------------
# Observed and expected share on load 4-5 in ten groups of expected load
bin <- cut(rank(score, ties.method = "first"), 10, labels = FALSE)
calib <- data.frame(group = 1:10, observed = tapply(q2$training_load >= 4, bin, mean) * 100,
                    expected = tapply(rowSums(P[, 4:5]), bin, mean) * 100)
print(calib, digits = 3); save_csv(calib, "q2_calibration.csv")
num["calib_max_gap"] <- max(abs(calib$observed - calib$expected))
# Is that gap unusual? Size in standard errors, and the chance that the largest of ten is this big
p45 <- rowSums(P[, 4:5])
calib_se <- 100 * sqrt(tapply(p45 * (1 - p45), bin, sum)) / as.vector(table(bin))
calib_z <- (calib$observed - calib$expected) / calib_se
num["calib_max_z"] <- max(abs(calib_z))
num["calib_max_z_p"] <- 1 - (1 - 2 * pnorm(-max(abs(calib_z))))^10
# -> The largest gap is 13 points, 2.1 standard errors. A gap that large somewhere in ten groups
#    is not unusual (p = 0.29).
# Those groups mix the positions, so they could hide a misfit within one. Players at each load by
# position: observed, expected from the main model, and expected with position free (section 5)
P_free <- predict(m_ppo, q2[c("position", "mins1000")])$fit
fit_pos <- expand.grid(position = levels(q2$position), load = 1:5)
fit_pos$observed <- as.vector(table(q2$position, q2$load))
fit_pos$main <- as.vector(rowsum(P, q2$position))
fit_pos$position_free <- as.vector(rowsum(P_free, q2$position))
fit_pos$gap_in_se <- with(fit_pos, (observed - main) / sqrt(main))      # Pearson residual
stopifnot(sum(fit_pos$observed) == nrow(q2), abs(sum(fit_pos$main) - nrow(q2)) < 1e-6)
print(fit_pos, digits = 3, row.names = FALSE); save_csv(fit_pos, "q2_fit_by_position.csv")
# -> The main model expects 32 forwards on loads 1-2 and 52 on load 3, but 26 and 64 are there. It
#    expects 52 on loads 4-5 and 46 are there. No single count is more than 1.8 standard errors
#    out, so the fit is adequate, but the gaps are where section 5 finds them. The freer model
#    matches every count to within one player.

# Influence: refit without each player in turn. Largest change in each estimate, in standard errors
b_all <- coef(m_main)[names(m_main$beta)]; se_all <- sqrt(diag(vcov(m_main)))[names(b_all)]
b_out <- t(sapply(seq_len(nrow(q2)), function(i) {
  coef(update(m_main, data = q2[-i, ]))[names(b_all)]
}))
influence <- data.frame(term = names(b_all), OR = exp(b_all), OR_min = exp(apply(b_out, 2, min)),
                        OR_max = exp(apply(b_out, 2, max)),
                        max_change_se = apply(abs(sweep(b_out, 2, b_all)), 2, max) / se_all)
print(influence, digits = 3, row.names = FALSE); save_csv(influence, "q2_influence.csv")
# -> No single player matters: leaving anyone out moves an estimate by at most 0.21 standard
#    errors.


# ---- E. Clubs in more detail -------------------------------------------------
# 95% profile likelihood interval for the spread between clubs (own quadrature code, because clmm
# has no profile method for it)
lrt_re <- as.numeric(2 * (logLik(m_re) - logLik(m_main)))
gh <- local({                                      # nodes and weights for a standard normal
  k <- 15; J <- matrix(0, k, k); i <- 1:(k - 1)
  J[cbind(i, i + 1)] <- J[cbind(i + 1, i)] <- sqrt(i)
  e <- eigen(J, symmetric = TRUE)
  list(z = e$values, w = e$vectors[1, ]^2)
})
X <- model.matrix(~ position + mins1000, q2)[, -1]; y <- q2$training_load
nll <- function(par, s) {
  a <- c(-Inf, par[1], par[1] + cumsum(exp(par[2:4])), Inf); eta <- drop(X %*% par[5:8])
  ll <- sapply(gh$z, function(z) {
    p_obs <- plogis(a[y + 1] - eta - s * z) - plogis(a[y] - eta - s * z)
    rowsum(log(p_obs), q2$team)
  })
  m <- apply(ll, 1, max); -sum(m + log(drop(exp(ll - m) %*% gh$w)))
}
start <- c(m_main$alpha[1], log(diff(m_main$alpha)), m_main$beta)
prof  <- function(s) -optim(start, nll, s = s, method = "BFGS")$value
stopifnot(abs(prof(0) - logLik(m_main)) < 0.01,              # checks the code
          abs(prof(sd_club) - logLik(m_re)) < 0.05)
drop_at <- function(s) 2 * (as.numeric(logLik(m_re)) - prof(s)) - qchisq(0.95, 1)
num["re_sd_lo"] <- if (drop_at(0) < 0) 0 else uniroot(drop_at, c(0, sd_club), tol = 1e-3)$root
num["re_sd_hi"] <- uniroot(drop_at, c(sd_club, 1.5), tol = 1e-3)$root
num["median_or_hi"] <- exp(sqrt(2) * qnorm(0.75) * num[["re_sd_hi"]])
club_range_hi <- 100 * plogis(coef(m_re)[["mins1000"]] * 2.5 - coef(m_re)[["3|4"]] +
                                qnorm(c(0.1, 0.9)) * num[["re_sd_hi"]])
num[c("club_p10_hi", "club_p90_hi")] <- club_range_hi; num
# -> The spread could be zero or up to 0.49 on the log odds scale. At that upper limit the chance
#    of load 4-5 is 17% at a low-load club and 43% at a high-load one.
# (d) What allowing for position and minutes does to the club comparison
club_test <- function(small, label) {
  a <- anova(small, update(small, . ~ . + team))
  data.frame(test = label, LRT = a$LR.stat[2], df = a$df[2], p = a[["Pr(>Chisq)"]][2])
}
cut_test <- function(k) {                                 # clubs in a logistic model at one cut-off
  g <- glm(I(training_load >= k) ~ position + mins1000, family = binomial, data = q2)
  a <- anova(g, update(g, . ~ . + team), test = "Chisq")
  data.frame(test = paste0("Load ", k, "+ v lower"), LRT = a$Deviance[2],
             df = a$Df[2], p = a[["Pr(>Chi)"]][2])
}
club_tests <- rbind(club_test(clm(load ~ 1, data = q2), "No adjustment"),
                    club_test(m_main, "Allowing for position and minutes"),
                    club_test(m_ppo, "Position odds ratios free at each cut-off"),
                    cut_test(3), cut_test(4))
# Do clubs differ in how load goes with minutes? One slope per club against one shared slope
a <- anova(m_club, update(m_club, . ~ . + mins1000:team))
club_tests <- rbind(club_tests, data.frame(test = "Separate minutes slope for each club",
                                           LRT = a$LR.stat[2], df = a$df[2],
                                           p = a[["Pr(>Chisq)"]][2]))
print(club_tests, digits = 3); save_csv(club_tests, "q2_club_tests.csv")
# -> Adjustment weakens the evidence (p = 0.006 to 0.034), so part of the raw gap between clubs
#    goes with position and minutes. Freeing position gives the same answer (p = 0.032). Clubs
#    differ more clearly in who is above low load (3+, p = 0.020) than in who is on high load
#    (4+, p = 0.12), but these two tests overlap. No sign that the minutes slope varies by club
#    (p = 0.64).
# (g) Do clubs help to predict the load of players the model has not seen? Ten-fold
# cross-validation, repeated 10 times. Score: log of the chance given to the actual load (higher
# is better). These five models were fixed before looking at the scores.
new_probs <- function(fit, d) {                    # chance of each load for new players
  b <- fit$beta; shift <- 0
  if (inherits(fit, "clmm")) {                     # add the estimated effect of the player's club
    shift <- ranef(fit)$team[as.character(d$team), 1]
  }
  X <- model.matrix(~ position + mins1000 + team, d)
  eta <- shift + if (length(b)) drop(X[, names(b), drop = FALSE] %*% b) else rep(0, nrow(d))
  cum <- cbind(0, sapply(fit$alpha, function(a) plogis(a - eta)), 1)
  cum[, -1] - cum[, -6]
}
cv_models <- list(
  "No characteristics"        = function(d) clm(load ~ 1, data = d),
  "Minutes"                   = function(d) clm(load ~ mins1000, data = d),
  "Position and minutes"      = function(d) clm(load ~ position + mins1000, data = d),
  "Plus club fixed effects"   = function(d) clm(load ~ position + mins1000 + team, data = d),
  "Plus club random intercept" = function(d) {
    clmm(load ~ position + mins1000 + (1 | team), data = d)
  })
stopifnot(max(abs(new_probs(m_main, q2) - P)) < 1e-6)               # checks the code
set.seed(6134); n_rep <- 10
cv_score <- array(NA, c(nrow(q2), n_rep, length(cv_models)))
cv_high <- cv_score                                # squared error for load 4-5 or not
for (r in 1:n_rep) {
  fold <- sample(rep(1:10, length.out = nrow(q2)))
  for (k in 1:10) for (j in seq_along(cv_models)) {
    test <- which(fold == k); pr <- new_probs(cv_models[[j]](q2[-test, ]), q2[test, ])
    cv_score[test, r, j] <- log(pr[cbind(seq_along(test), q2$training_load[test])])
    cv_high[test, r, j] <- (rowSums(pr[, 4:5]) - (q2$training_load[test] >= 4))^2
  }
}
stopifnot(!anyNA(cv_score))
player_score <- apply(cv_score, c(1, 3), mean)     # each player's score, averaged over repeats
gain <- player_score - player_score[, 3]           # against the main model
cv <- data.frame(model = names(cv_models), log_score = colSums(player_score),
                 gain_on_main = colSums(gain), gain_se = apply(gain, 2, sd) * sqrt(nrow(q2)),
                 gain_se_by_club = apply(rowsum(gain, q2$team), 2, sd) * sqrt(nlevels(q2$team)),
                 brier_high = apply(cv_high, 3, mean))
print(cv, digits = 4, row.names = FALSE); save_csv(cv, "q2_cross_validation.csv")
# -> Position and minutes together improve on no characteristics (by 15.2, standard error 6.4).
#    Most of that is minutes: adding position gains only 2.4 (3.4). Club fixed effects make the
#    predictions worse (-8.7, 6.5), because 23 club terms fitted to about 26 players each pick up
#    noise. The random intercept changes nothing clear (+0.6, 2.0). So even if clubs differ, knowing
#    the club adds little to predicting one player's load. The standard errors are approximate,
#    because the ten training sets overlap.
#    Players at one club are not independent, but allowing for that (gain_se_by_club) gives
#    similar or smaller standard errors and the same reading. The gain for load 4-5 is small for
#    every model (Brier score 0.227 to 0.232, against 0.233 with no characteristics).


# ---- F. Ashford's squad ------------------------------------------------------
ash_row_order <- clubs$club == "Ashford United"
num["ash_rank"] <- which(ash_row_order)                                 # 1 = lowest adjusted load
# p_high: chance of load 4-5 under the league pattern. p_as_high and p_as_low: chance of a load
# at least as high, or as low, as the one the player has.
squad <- data.frame(q2[ash, c("position", "age", "minutes_played", "training_load")],
                    p_high = 100 * rowSums(P[ash, 4:5]),
                    p_as_high = 100 * sapply(which(ash), function(i) {
                      sum(P[i, q2$training_load[i]:5])
                    }),
                    p_as_low  = 100 * sapply(which(ash), function(i) {
                      sum(P[i, 1:q2$training_load[i]])
                    }))
squad <- squad[order(squad$p_as_high), ]
print(squad, digits = 3)
save_csv(squad, "q2_ashford.csv")
# -> Ashford has 7 of 25 players on load 4-5, against 9.5 expected from positions and minutes.
#    Its odds ratio is 0.57 (0.28 to 1.15), or 0.83 (0.55 to 1.25) in the random intercept model,
#    so its loads look lowish but not clearly different. The defender on load 5 with 1,879
#    minutes stands out most (5% chance), but one such player is expected in a squad of 25.

save_csv(data.frame(name = names(num), value = unname(num)), "q2_extra_numbers.csv")
num <- q2_main_num                                 # put the report's numbers back
