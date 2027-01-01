# =============================================================================
# Ian and Mahin Q2 analysis.R - complete analysis for Question 2 (training load)
# Q2: Which player characteristics are associated with training load, and do clubs
#     differ in the training loads they set once position and playing time are
#     taken into account?
#
# Run from the project root:
#   source("code/q2_original/Ian and Mahin Q2 analysis.R", echo = TRUE)
# Every table, figure and number is saved in outputs/q2/. Takes about four to seven minutes, mostly
# the simulations in section 7. Conclusions are in the comments, and summed up in section 11.
# Starting point: the candidate training load model in
# code/exploratory/06_question_scoping.R.
#
# Contents, with the main file each section saves:
#   1 Data                    2 Exploratory analysis (q2_eda*.pdf, q2_eda*.csv)
#   3 Model selection (q2_selection.csv, q2_all_subsets.csv)
#   4 Odds ratios and probabilities (q2_odds_ratios.csv, q2_probabilities.csv)
#   5 Proportional odds: test, size, and what it changes (q2_position_by_model.csv,
#     q2_position_by_cutoff.csv, q2_players.pdf)
#   6 Goodness of fit (q2_fit.pdf, q2_fit_by_position.csv)
#   7 Clubs (q2_clubs.csv, q2_club_tests.csv, q2_club_shuffle.csv, q2_cross_validation.csv)
#   8 Robustness (q2_robustness.csv)       9 Ashford (q2_ashford*.csv)
#   10 Club figure (q2_clubs.pdf)          11 Conclusions and limitations
# Single numbers are in q2_numbers.csv, and the main results together in q2_key_results.csv.
# =============================================================================
source("code/00_setup.R")
library(ordinal)                                   # clm(), clmm(): ordinal models
q2_out <- "outputs/q2"
dir.create(q2_out, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(q2_out, name), row.names = FALSE)
num <- c()                                         # single numbers quoted in the text

# ---- 1. Data ----------------------------------------------------------------------------------
q2 <- players
q2$load     <- factor(q2$training_load, levels = 1:5, ordered = TRUE)
q2$mins1000 <- q2$minutes_played / 1000            # minutes in thousands
num["n"] <- nrow(q2); num["clubs"] <- nlevels(q2$team)
num["squad_min"] <- min(table(q2$team)); num["squad_max"] <- max(table(q2$team))
q2$age5 <- (q2$age - 25) / 5                      # centred, in steps of five years
q2$bmi_c <- q2$bmi - 23                            # centred: helps the fitting converge
stopifnot(!anyNA(q2))

# ---- 2. Exploratory analysis ------------------------------------------------------------------
load_counts <- table(q2$load); load_counts
num[paste0("load", 1:5)] <- load_counts
num["high_pc"] <- 100 * mean(q2$training_load >= 4)
q2$min_third <- cut(q2$mins1000, quantile(q2$mins1000, 0:3 / 3), include.lowest = TRUE,
                    labels = c("Lowest third", "Middle third", "Highest third"))
describe <- function(g) {
  data.frame(group = levels(g), n = as.vector(table(g)),
             low  = as.vector(100 * tapply(q2$training_load <= 2, g, mean)),
             mid  = as.vector(100 * tapply(q2$training_load == 3, g, mean)),
             high = as.vector(100 * tapply(q2$training_load >= 4, g, mean)),
             mean_minutes = as.vector(tapply(q2$minutes_played, g, mean)))
}
eda <- rbind(describe(q2$position), describe(q2$min_third)); eda
save_csv(eda, "q2_eda.csv")
num["min_cut1"] <- 1000 * quantile(q2$mins1000, 1 / 3)
num["min_cut2"] <- 1000 * quantile(q2$mins1000, 2 / 3)
# Age, body mass index and previous injuries at low (1-2) and high (4-5) load
band <- cut(q2$training_load, c(0, 2, 3, 5), labels = c("low", "mid", "high"))
for (v in c("age", "bmi", "prev_injuries")) {
  num[paste0(v, "_low")] <- mean(q2[[v]][band == "low"])
  num[paste0(v, "_high")] <- mean(q2[[v]][band == "high"])
}
# Spread and range of the numeric characteristics
eda_num <- do.call(rbind, lapply(c("minutes_played", "age", "bmi", "prev_injuries"), function(v) {
  x <- q2[[v]]
  data.frame(variable = v, mean = mean(x), sd = sd(x), min = min(x), max = max(x),
             spearman_with_load = cor(x, q2$training_load, method = "spearman"))
}))
print(eda_num, digits = 3); save_csv(eda_num, "q2_eda_numeric.csv")
# -> Minutes has the clearest link with load (Spearman 0.20). The other three are weak (below
#    0.07).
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
# The same comparison among players with similar minutes, with no model involved
pos_mins <- expand.grid(position = levels(q2$position), minutes = levels(q2$min_third),
                        stringsAsFactors = FALSE)
pos_mins[c("n", "low", "high")] <- t(mapply(function(p, m) {
  x <- q2$training_load[q2$position == p & q2$min_third == m]
  c(length(x), 100 * mean(x <= 2), 100 * mean(x >= 4))
}, pos_mins$position, pos_mins$minutes))
print(pos_mins, digits = 2); save_csv(pos_mins, "q2_eda_position_by_minutes.csv")
# -> In every third of minutes, a smaller share of forwards than of defenders is on load 1-2: 23%
#    against 43%, 18% against 30%, and 0% against 24% (only 13 forwards in the last). For load 4-5
#    the order is not the same in every third: 30% against 20%, 33% against 36%, 62% against 39%.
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
pdf(file.path(q2_out, "q2_eda.pdf"), width = 7.5, height = 5, pointsize = 9)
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
# Raw club differences: share on load 4-5
club_raw <- 100 * tapply(q2$training_load >= 4, q2$team, mean); sort(round(club_raw))
num["club_raw_min"] <- min(club_raw); num["club_raw_max"] <- max(club_raw)
club_mins <- tapply(q2$minutes_played, q2$team, mean)
num["club_mins_min"] <- min(club_mins); num["club_mins_max"] <- max(club_mins)
num["club_mins_cor"] <- cor(club_mins, club_raw, method = "spearman")
# Figure: loads at each club, and whether clubs with more minutes per player have higher loads
pdf(file.path(q2_out, "q2_eda_clubs.pdf"), width = 7, height = 4, pointsize = 9)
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

# ---- 3. Model selection -----------------------------------------------------------------------
# Proportional odds model, because load is ordered with five levels. Backward selection
# from all five characteristics; the LRT at 5% decides, as in Q1. Injury is left out:
# it is an outcome of the season, analysed in Q1, not a characteristic of the player.
labels <- c(position = "Position", mins1000 = "Minutes played", age5 = "Age",
            bmi_c = "Body mass index", prev_injuries = "Previous injuries")
fit <- clm(load ~ position + mins1000 + age5 + bmi_c + prev_injuries, data = q2)
steps <- NULL
repeat {
  d <- drop1(fit, test = "Chisq")[-1, ]
  p <- d[["Pr(>Chi)"]]; worst <- which.max(p)
  term <- rownames(d)[worst]
  if (p[worst] < 0.05) {                           # nothing left to drop: record the kept terms
    steps <- rbind(steps, data.frame(term = labels[rownames(d)], LRT = d$LRT, df = d$Df, p = p,
                                     action = "kept"))
    break
  }
  steps <- rbind(steps, data.frame(term = labels[term], LRT = d$LRT[worst], df = d$Df[worst],
                                   p = p[worst], action = "dropped"))
  fit <- update(fit, as.formula(paste(". ~ . -", term)))
}
print(steps, digits = 3); save_csv(steps, "q2_selection.csv")
m_main <- clm(load ~ position + mins1000, data = q2)
stopifnot(isTRUE(all.equal(as.numeric(logLik(m_main)), as.numeric(logLik(fit)))))
summary(m_main)

# -> Body mass index, age and previous injuries drop out (p = 0.28, 0.21, 0.15). Position (p =
#    0.009) and minutes (p < 0.001) stay.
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
# How large could the dropped associations be? Each is added back alone to the final model
dropped <- do.call(rbind, lapply(c("age5", "bmi_c", "prev_injuries"), function(v) {
  f <- update(m_main, as.formula(paste(". ~ . +", v))); ci <- exp(confint(f)[v, ])
  data.frame(term = labels[[v]], per = if (v == "age5") "5 years" else "1 unit",
             OR = exp(coef(f)[[v]]), lower = ci[[1]], upper = ci[[2]])
}))
print(dropped, digits = 3); save_csv(dropped, "q2_dropped_terms.csv")
# -> "No clear association" is not "no association": five years of age could go with an odds
#    ratio from 0.94 to 1.36, and one more previous injury with 0.97 to 1.25.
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

# Extra curved and interaction terms, each added alone to the final model
extra <- do.call(rbind, lapply(c("I(mins1000^2)", "position:mins1000", "age5 + I(age5^2)",
                                   "position*age5", "mins1000*age5"),
  function(t) {
    a <- anova(m_main, update(m_main, as.formula(paste(". ~ . +", t))))
    data.frame(added = t, LRT = a$LR.stat[2], df = a$df[2], p = a[["Pr(>Chisq)"]][2])
  }))
print(extra, digits = 3); save_csv(extra, "q2_extra_terms.csv")
# Position without allowing for minutes
a <- anova(clm(load ~ 1, data = q2), clm(load ~ position, data = q2))
num["pos_unadj_p"] <- a[["Pr(>Chisq)"]][2]
# -> No curved or interaction term is needed (p from 0.21 to 0.48). Position is not clear on its
#    own (p = 0.11) but is once minutes are in the model (p = 0.009). Forwards have the highest
#    odds of a higher load for their minutes, yet play the fewest minutes, which hides it.

# ---- 4. Odds ratios (profile likelihood intervals) and estimated probabilities ----------------
or_row <- function(fit, term, label) {
  ci <- confint(fit, type = "profile")[term, ]
  data.frame(effect = label, OR = exp(coef(fit)[[term]]),
             lower = exp(min(ci)), upper = exp(max(ci)))
}
m_age <- update(m_main, . ~ . + age5)
ors <- rbind(or_row(m_main, "positionMID", "MID"),
             or_row(m_main, "positionFWD", "FWD"),
             or_row(m_main, "positionGK", "GK"),
             or_row(m_main, "mins1000", "minutes"), or_row(m_age, "age5", "age5"))
print(ors, digits = 3); save_csv(ors, "q2_odds_ratios.csv")

# All six position comparisons, with Holm-adjusted p-values because six are made
pairs <- t(combn(levels(q2$position), 2))
b_pos <- c(DEF = 0, setNames(coef(m_main)[paste0("position", c("MID", "FWD", "GK"))],
                             c("MID", "FWD", "GK")))
V_pos <- matrix(0, 4, 4, dimnames = list(names(b_pos), names(b_pos)))
pos_coef <- paste0("position", names(b_pos)[-1])
V_pos[-1, -1] <- vcov(m_main)[pos_coef, pos_coef]
pos_pairs <- do.call(rbind, lapply(1:6, function(i) {
  lo <- pairs[i, 1]; hi <- pairs[i, 2]; est <- b_pos[[hi]] - b_pos[[lo]]
  se <- sqrt(V_pos[hi, hi] + V_pos[lo, lo] - 2 * V_pos[hi, lo])
  data.frame(comparison = paste(hi, "v", lo), OR = exp(est), lower = exp(est - 1.96 * se),
             upper = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
}))
pos_pairs$p_holm <- p.adjust(pos_pairs$p, "holm")
print(pos_pairs, digits = 3); save_csv(pos_pairs, "q2_position_pairs.csv")
# -> Only forwards against defenders is clear after allowing for six comparisons (Holm p =
#    0.008). Midfielders against defenders is borderline (0.056). Goalkeepers do not clearly
#    differ from anyone.

# Estimated probability of load 4 or 5, with a 95% interval built on the logit scale
p_high <- function(fit, pos, mins) {
  b <- coef(fit); L <- setNames(numeric(length(b)), names(b))
  L["3|4"] <- -1; L["mins1000"] <- mins; if (pos != "DEF") L[paste0("position", pos)] <- 1
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% vcov(fit) %*% L))
  100 * plogis(c(est, est - 1.96 * se, est + 1.96 * se))
}
probs <- expand.grid(position = levels(q2$position), minutes = c(1500, 2500, 3500),
                     stringsAsFactors = FALSE)
probs[c("p", "lower", "upper")] <- t(mapply(p_high, probs$position, probs$minutes / 1000,
                                           MoreArgs = list(fit = m_main)))
print(probs, digits = 3); save_csv(probs, "q2_probabilities.csv")
# The same results as differences in that probability, in percentage points. The intervals use
# 10,000 draws from the approximate normal distribution of the estimates.
set.seed(6134)
draws <- rbind(coef(m_main), MASS::mvrnorm(10000, coef(m_main), vcov(m_main)))   # row 1 = estimate
high_chance <- function(pos, mins) {
  shift <- if (pos == "DEF") 0 else draws[, paste0("position", pos)]
  100 * plogis(shift + draws[, "mins1000"] * mins - draws[, "3|4"])
}
diff_row <- function(label, a, b) {
  d <- a - b; q <- quantile(d[-1], c(0.025, 0.975))
  data.frame(comparison = label, difference = d[1], lower = q[[1]], upper = q[[2]])
}
base <- high_chance("DEF", 2.5)
prob_diffs <- rbind(diff_row("MID v DEF, 2,500 minutes", high_chance("MID", 2.5), base),
                    diff_row("FWD v DEF, 2,500 minutes", high_chance("FWD", 2.5), base),
                    diff_row("GK v DEF, 2,500 minutes", high_chance("GK", 2.5), base),
                    diff_row("DEF, 3,500 v 2,500 minutes", high_chance("DEF", 3.5), base))
print(prob_diffs, digits = 3); save_csv(prob_diffs, "q2_probability_differences.csv")
# -> At 2,500 minutes the chance of load 4-5 is 15 percentage points higher for forwards than for
#    defenders (6 to 25), IF position has the same odds ratio at every cut-off. Section 5(d) shows
#    that this gap shrinks without that assumption. For defenders, 3,500 minutes against 2,500
#    goes with 16 points more (10 to 22).

# ---- 5. Proportional odds assumption ----------------------------------------------------------
# (a) Test: let each term have its own coefficient at every cut-off
po <- function(fit, data_label) {
  t <- nominal_test(fit)[-1, ]
  data.frame(data = data_label, term = rownames(t), LRT = t$LRT, df = t$Df, p = t[["Pr(>Chi)"]])
}
q2$load4 <- factor(pmax(q2$training_load, 2), ordered = TRUE)      # loads 1 and 2 merged
m_merge  <- clm(load4 ~ position + mins1000, data = q2)
po_tests <- rbind(po(m_main, "all"), po(m_merge, "merged")); print(po_tests, digits = 3)
save_csv(po_tests, "q2_po_tests.csv")
# (b) Size: separate logistic regressions at each cut-off
cuts <- do.call(rbind, lapply(2:5, function(k) {
  g <- glm(I(training_load >= k) ~ position + mins1000, family = binomial, data = q2)
  se <- sqrt(diag(vcov(g)))
  data.frame(cut = paste0(k, "+ v lower"), term = names(coef(g))[-1], OR = exp(coef(g))[-1],
             lower = exp(coef(g) - 1.96 * se)[-1], upper = exp(coef(g) + 1.96 * se)[-1])
}))
print(cuts, digits = 2, row.names = FALSE); save_csv(cuts, "q2_po_by_cutoff.csv")
# -> Minutes meets the assumption (p = 0.74). Position is doubtful (p = 0.08): the forward odds
#    ratio is 0.61, 3.08, 1.43 and 2.53 at the four cut-offs. The first rests on only 20 players
#    on load 1.
# (c) Consequence: let position have its own odds ratio at every cut-off (partial proportional
# odds) and compare the estimated chance of each load at 2,500 minutes
m_ppo <- clm(load ~ mins1000, nominal = ~ position, data = q2)
num["aic_ppo"] <- AIC(m_ppo); num["bic_ppo"] <- BIC(m_ppo)
num["ppo_minutes_OR"] <- exp(coef(m_ppo)[["mins1000"]])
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
# (d) Which position results survive without the assumption? First, is position associated with
# load in any way? This compares minutes only with position free at every cut-off (12 df).
a <- anova(clm(load ~ mins1000, data = q2), m_ppo)
num[c("pos_free_LRT", "pos_free_df", "pos_free_p")] <-
  c(a$LR.stat[2], a$df[2], a[["Pr(>Chisq)"]][2])
# Then the differences from defenders at 2,500 minutes, in percentage points, from both models,
# for being above low load (3+) and on high load (4-5). Intervals use 10,000 draws, as in section 4.
set.seed(6134)
draws_ppo <- rbind(coef(m_ppo), MASS::mvrnorm(10000, coef(m_ppo), vcov(m_ppo)))
above <- function(model, pos, cut) {               # chance of a load above the cut-off
  main <- model == "Same odds ratio at each cut-off"
  D <- if (main) draws else draws_ppo
  shift <- if (pos == "DEF") 0 else if (main) D[, paste0("position", pos)] else
    -D[, paste0(cut, ".position", pos)]            # a higher threshold means lower loads
  alpha <- D[, if (main) cut else paste0(cut, ".(Intercept)")]
  100 * plogis(shift + D[, "mins1000"] * 2.5 - alpha)
}
pos_models <- expand.grid(position = c("MID", "FWD", "GK"), cut = c("2|3", "3|4"),
                          model = c("Same odds ratio at each cut-off", "Free at each cut-off"),
                          stringsAsFactors = FALSE)
pos_models <- cbind(
  outcome = ifelse(pos_models$cut == "2|3", "Load 3 or more", "Load 4 or 5"), pos_models,
  do.call(rbind, lapply(seq_len(nrow(pos_models)), function(i) with(pos_models[i, ], {
    diff_row("", above(model, position, cut), above(model, "DEF", cut))[-1]
  }))))
# Check of the code: the free model must give the same chances as predict() in (c)
stopifnot(abs(above("Free at each cut-off", "FWD", "3|4")[1] -
                sum(po_cons$partial[po_cons$position == "FWD" & po_cons$load >= 4])) < 1e-4)
# Check of the intervals: refit both models to 1,000 resamples of the players. This does not
# rely on the estimates being normal, which could fail with few forwards on low loads.
gaps_from_defenders <- function(fit) {             # same order as the rows of pos_models
  pr <- predict(fit, new)$fit; rownames(pr) <- levels(q2$position)
  above_low <- rowSums(pr[, 3:5]); high <- rowSums(pr[, 4:5]); others <- c("MID", "FWD", "GK")
  100 * c(above_low[others] - above_low["DEF"], high[others] - high["DEF"])
}
stopifnot(max(abs(c(gaps_from_defenders(m_main), gaps_from_defenders(m_ppo)) -
                    pos_models$difference)) < 1e-3)
set.seed(6134)
boot_gaps <- replicate(1000, {
  d <- q2[sample.int(nrow(q2), replace = TRUE), ]
  c(gaps_from_defenders(clm(load ~ position + mins1000, data = d)),
    gaps_from_defenders(suppressWarnings(clm(load ~ mins1000, nominal = ~ position, data = d))))
})
stopifnot(!anyNA(boot_gaps))
pos_models[c("boot_lower", "boot_upper")] <- t(apply(boot_gaps, 1, quantile, c(0.025, 0.975)))
print(pos_models, digits = 3, row.names = FALSE)
save_csv(pos_models, "q2_position_by_model.csv")
# -> Position is associated with load without the assumption (p = 0.007, 12 df). But the size of
#    the forward gap depends on it. Freed, forwards are 19 points above defenders for load 3 or
#    more (9 to 27), and 9 points for load 4-5 (-2 to 20), not the 15 (6 to 25) of the main
#    model. Resampling gives nearly the same intervals. Midfielders change little.
# (e) That pattern was noticed after looking at all the cut-offs. Does it survive allowing for
# the 12 comparisons (three positions, four cut-offs)? Odds ratios are from the freer model.
b_free <- coef(m_ppo); V_free <- vcov(m_ppo)
by_cut <- expand.grid(position = c("MID", "FWD", "GK"), cut = names(m_main$alpha),
                      stringsAsFactors = FALSE)
id <- paste0(by_cut$cut, ".position", by_cut$position)
z <- -b_free[id] / sqrt(diag(V_free)[id])          # a higher threshold means lower loads
by_cut <- data.frame(position = by_cut$position, load = paste0(rep(2:5, each = 3), "+ v lower"),
                     OR = exp(-b_free[id]), lower = exp(-b_free[id] * (1 - 1.96 / z)),
                     upper = exp(-b_free[id] * (1 + 1.96 / z)), p = 2 * pnorm(-abs(z)))
flip <- by_cut$lower > by_cut$upper                # negative estimates give the limits reversed
by_cut[flip, c("lower", "upper")] <- by_cut[flip, c("upper", "lower")]
by_cut$p_holm <- p.adjust(by_cut$p, "holm")
print(by_cut, digits = 3, row.names = FALSE); save_csv(by_cut, "q2_position_by_cutoff.csv")
# Is the forward odds ratio really larger at 3+ than at 4+? Ratio of the two, with its interval
two <- c("2|3.positionFWD", "3|4.positionFWD"); w2 <- c(-1, 1)
r_est <- sum(w2 * b_free[two]); r_se <- sqrt(drop(t(w2) %*% V_free[two, two] %*% w2))
num[c("fwd_or_ratio", "fwd_or_ratio_lo", "fwd_or_ratio_hi")] <-
  exp(r_est + c(0, -1.96, 1.96) * r_se)
num["fwd_or_ratio_p"] <- 2 * pnorm(-abs(r_est / r_se))
num[c("fwd_or_ratio", "fwd_or_ratio_lo", "fwd_or_ratio_hi", "fwd_or_ratio_p")]
# -> Forwards have higher odds than defenders of being above low load (odds ratio 2.93, Holm p =
#    0.001). It is the only one of the 12 comparisons that is clear after adjustment, so the
#    low-load result is firm. The forward odds ratio is about 1.9 times as large at 3+ as at 4+
#    (1.1 to 3.4, p = 0.02), but this contrast was picked after seeing the pattern, so it is
#    only a sign that the gap shrinks. For load 4-5 the two models disagree on whether the gap is
#    clear, but not on its direction, and 9 points (-2 to 20) does not rule out 15.
# Figure: the player results. (a) main model; (b) what the assumption does to the position results
pdf(file.path(q2_out, "q2_players.pdf"), width = 7, height = 3.2, pointsize = 9)
layout(matrix(1:2, 1), widths = c(1, 1.15))
par(mar = c(3.4, 3.4, 1.8, 0.6), mgp = c(2.2, 0.6, 0), las = 1)
pos_col <- c(DEF = "grey30", MID = "#0072B2", FWD = "#D55E00", GK = "#009E73")
grid <- seq(500, 3800, 50)
plot(NA, xlim = range(grid), ylim = c(0, 80), xlab = "Minutes played", cex.main = 1, xaxt = "n",
     ylab = "Chance of load 4 or 5 (%)", main = "(a) Main model: minutes and position")
axis(1, at = seq(1000, 3000, 1000))
for (p in names(pos_col)) {                        # drawn only over the minutes that position plays
  inside <- grid[grid >= min(q2$minutes_played[q2$position == p]) &
                   grid <= max(q2$minutes_played[q2$position == p])]
  lines(inside, sapply(inside / 1000, function(m) p_high(m_main, p, m)[1]), col = pos_col[p],
        lwd = 2, lty = match(p, names(pos_col)))
}
legend("topleft", pos_names[names(pos_col)], col = pos_col, lwd = 2, lty = 1:4, bty = "n",
       cex = 0.9)
par(mar = c(3.4, 7.4, 1.8, 0.6))
y <- c(3, 2, 1, 7, 6, 5); free <- pos_models$model == "Free at each cut-off"
plot(NA, xlim = c(-24, max(pos_models$upper)), ylim = c(0.5, 9.2), yaxt = "n",
     ylab = "", xlab = "Points above defenders, 2,500 minutes", cex.main = 1,
     main = "(b) Does the assumption matter?")
segments(0, 0, 0, 8.1, lty = 2, col = "grey60")
axis(2, y, rep(c("Midfielder", "Forward", "Goalkeeper"), 2), tick = FALSE)
text(par("usr")[1], c(3.75, 7.75), c("Load 3 or more", "Load 4 or 5"), font = 2, adj = -0.05,
     cex = 0.9)
for (f in c(FALSE, TRUE)) {
  d <- pos_models[free == f, ]; yy <- y + if (f) -0.16 else 0.16
  segments(d$lower, yy, d$upper, yy, col = if (f) "#D55E00" else "grey30")
  points(d$difference, yy, pch = if (f) 21 else 16, bg = "white",
         col = if (f) "#D55E00" else "grey30")
}
legend("topright", c("Same odds ratio at each cut-off", "Free at each cut-off"), cex = 0.8,
       pch = c(16, 21), col = c("grey30", "#D55E00"), pt.bg = "white", bty = "n")
dev.off()

# ---- 6. Goodness of fit -----------------------------------------------------------------------
# Ordinal Hosmer-Lemeshow test (Fagerland and Hosmer, 2013): group players by expected load
# score, compare observed and expected counts at every load level.
fit_probs <- function(fit, data) {
  X <- model.matrix(~ position + mins1000, data)[, -1]
  eta <- drop(X %*% fit$beta[colnames(X)])
  cum <- cbind(sapply(fit$alpha, function(a) plogis(a - eta)), 1)
  cbind(cum[, 1], t(apply(cum, 1, diff)))
}
P <- fit_probs(m_main, q2)
stopifnot(max(abs(P[cbind(seq_len(nrow(q2)), q2$training_load)] - fitted(m_main))) < 1e-6)
score <- drop(P %*% 1:5)
hl_ord <- function(P, y, g) {
  s <- drop(P %*% seq_len(ncol(P))); bin <- cut(rank(s, ties.method = "first"), g)
  O <- unclass(table(bin, factor(y, levels = seq_len(ncol(P))))); E <- rowsum(P, bin)
  C <- sum((O - E)^2 / E); df <- (g - 2) * (ncol(P) - 1) + ncol(P) - 2
  data.frame(groups = g, statistic = C, df = df, p = pchisq(C, df, lower.tail = FALSE),
             smallest_expected = min(E))
}
fit_tests <- do.call(rbind, lapply(c(6, 8, 10, 12), function(g) hl_ord(P, q2$training_load, g)))
print(fit_tests, digits = 3); save_csv(fit_tests, "q2_fit_tests.csv")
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
# -> No clear misfit with 6, 8, 10 or 12 groups (p from 0.21 to 0.45). The largest gap, 13 points
#    in group 7, is 2.1 standard errors. A gap that large somewhere in ten groups is not unusual
#    (p = 0.29).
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

# Residuals: actual load minus expected load. Averaged in bins, about 95% should lie inside the
# bands. Minutes checks the straight-line term; age checks a characteristic left out.
resid_load <- q2$training_load - score
pdf(file.path(q2_out, "q2_fit.pdf"), width = 7, height = 2.6, pointsize = 9)
par(mfrow = c(1, 3), mar = c(3.4, 3.4, 1.8, 0.6), mgp = c(2.1, 0.6, 0))
bp <- function(x, xlab, title) {
  arm::binnedplot(x, resid_load, nclass = 20, xlab = xlab, ylab = "Average residual (load levels)",
                  main = title, cex.main = 1, col.int = "grey50")
  r <- arm::binned.resids(x, resid_load, nclass = 20)$binned
  sum(abs(r[, "ybar"]) > r[, "2se"])                    # number of bins outside the bands
}
out <- c(bp(score, "Expected load", "(a) By expected load"),
         bp(q2$minutes_played, "Minutes played", "(b) By minutes played"),
         bp(q2$age, "Age (years)", "(c) By age"))
dev.off()
num[c("bins_out_fitted", "bins_out_minutes", "bins_out_age")] <- out; out
# -> One bin outside the bands for expected load, one for minutes, none for age, out of about 20
#    each. That is what chance alone would give, so the straight-line minutes term is adequate.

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

# ---- 7. Clubs, after allowing for position and minutes ----------------------------------------
# (a) Fixed effects, coded so that each club is compared with the average club
contrasts(q2$team) <- contr.sum(nlevels(q2$team))
m_club <- clm(load ~ position + mins1000 + team, data = q2)
a <- anova(m_main, m_club)
num[c("club_LRT", "club_df", "club_p")] <- c(a$LR.stat[2], a$df[2], a[["Pr(>Chisq)"]][2])
num[c("aic_main", "aic_club")] <- c(AIC(m_main), AIC(m_club))
num[c("bic_main", "bic_club")] <- c(BIC(m_main), BIC(m_club))
idx <- grep("^team", names(coef(m_club))); C <- contr.sum(nlevels(q2$team))
est <- drop(C %*% coef(m_club)[idx]); se <- sqrt(diag(C %*% vcov(m_club)[idx, idx] %*% t(C)))
clubs <- data.frame(club = levels(q2$team), n = as.vector(table(q2$team)),
                    raw_high = as.vector(club_raw),
                    OR = exp(est), lower = exp(est - 1.96 * se), upper = exp(est + 1.96 * se))
# (b) Random intercept: clubs as a sample from a wider population of clubs
m_re <- clmm(load ~ position + mins1000 + (1 | team), data = q2, nAGQ = 10)
summary(m_re)
clubs$OR_random <- exp(ranef(m_re)$team[clubs$club, 1])
re_se <- setNames(sqrt(as.vector(m_re$condVar)), rownames(ranef(m_re)$team))[clubs$club]
clubs$random_lower <- clubs$OR_random * exp(-1.96 * re_se)       # takes the club spread as known
clubs$random_upper <- clubs$OR_random * exp(1.96 * re_se)
sd_club <- unname(m_re$ST$team[1, 1])
lrt_re  <- as.numeric(2 * (logLik(m_re) - logLik(m_main)))
num["re_sd"] <- sd_club; num["re_lrt"] <- lrt_re; num["aic_re"] <- AIC(m_re)
num["re_p"] <- pchisq(lrt_re, 1, lower.tail = FALSE) / 2   # halved: a variance cannot be negative
num["icc"] <- sd_club^2 / (sd_club^2 + pi^2 / 3)
num["median_or"] <- exp(sqrt(2) * qnorm(0.75) * sd_club)   # typical odds ratio between two clubs
# 95% profile likelihood interval for the club standard deviation (own quadrature code,
# because clmm has no profile method for it)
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
# (c) The fixed-effect test uses 23 df with about 26 players a club, so check its p-value by
# simulating loads from the model without clubs (parametric bootstrap, 1,999 data sets).
# The same data sets also check two tests that rely on small counts (only 20 players are on load
# 1): the proportional odds test for position (section 5) and the ten-group fit test (section 6).
set.seed(6134); B <- 1999
cumP <- t(apply(P, 1, cumsum))
boot <- replicate(B, {
  d <- q2
  d$load <- factor(1 + rowSums(runif(nrow(d)) > cumP[, 1:4]), levels = 1:5, ordered = TRUE)
  small <- clm(load ~ position + mins1000, data = d)
  ll <- as.numeric(logLik(small))
  free <- suppressWarnings(clm(load ~ mins1000, nominal = ~ position, data = d))
  c(club = 2 * (as.numeric(logLik(update(small, . ~ . + team))) - ll),
    po = 2 * (as.numeric(logLik(free)) - ll),
    fit = hl_ord(fit_probs(small, q2), as.integer(d$load), 10)$statistic)
})
stopifnot(all(is.finite(boot)))
boot_p <- function(row, actual) (1 + sum(boot[row, ] >= actual)) / (B + 1)
num["club_p_boot"] <- boot_p("club", num[["club_LRT"]]); num["boot_B"] <- B
num["po_position_p_boot"] <- boot_p("po", 2 * as.numeric(logLik(m_ppo) - logLik(m_main)))
num["fit10_p_boot"] <- boot_p("fit", fit_tests$statistic[fit_tests$groups == 10])
print(num[c("club_p_boot", "po_position_p_boot", "fit10_p_boot")], digits = 3)
# -> By simulation, p = 0.050 for clubs. The proportional odds test for position gives p = 0.090
#    (usual test 0.078) and the fit test p = 0.39, so sparse counts do not change either
#    answer: the assumption is doubtful for position, not rejected, and the fit is adequate.
num["boot_mean_LRT"] <- mean(boot["club", ])                    # 23 if the usual test were exact
# The same check for the random intercept test (499 data sets, as each fit is slow). Both the
# actual and the simulated statistics use the faster Laplace approximation.
re_stat <- function(d) {
  as.numeric(2 * (logLik(clmm(load ~ position + mins1000 + (1 | team), data = d)) -
                    logLik(clm(load ~ position + mins1000, data = d))))
}
set.seed(6134); B_re <- 499
boot_re <- replicate(B_re, {
  d <- q2
  d$load <- factor(1 + rowSums(runif(nrow(d)) > cumP[, 1:4]), levels = 1:5, ordered = TRUE)
  re_stat(d)
})
stopifnot(!anyNA(boot_re))
num["re_p_boot"] <- (1 + sum(boot_re >= re_stat(q2))) / (B_re + 1); num["boot_B_re"] <- B_re
clubs <- clubs[order(clubs$OR), ]
print(clubs, digits = 2, row.names = FALSE)
save_csv(clubs, "q2_clubs.csv")
num["club_ci_out"] <- sum(clubs$lower > 1 | clubs$upper < 1)
num["club_random_ci_out"] <- sum(clubs$random_lower > 1 | clubs$random_upper < 1)
# -> Fixed effects: p = 0.034, or 0.050 by simulation, so the usual test is slightly generous.
#    Random intercept: p = 0.063, or 0.036 by simulation (give or take 0.016), so the usual
#    halved p-value is cautious here. Checked properly, the two approaches agree: some
#    evidence that clubs differ. AIC does not support 23 club terms (1725.2 against 1716.1) and
#    barely supports the random intercept (1715.7). The random intercept pulls every club towards
#    the average and no interval then excludes it, so the data do not say WHICH clubs differ.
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
# (e) A test that does not need proportional odds: shuffle the club labels among players of the
# same position and minutes third (12 groups), so every squad keeps its make-up. The statistic
# adds up, over clubs, the squared total residual (actual minus expected load) over squad size.
shuffle_test <- function(d, resid, B = 9999, minutes_group = d$min_third) {
  stat <- function(team) sum(tapply(resid, team, sum)^2 / table(team))
  groups <- split(seq_len(nrow(d)), interaction(d$position, minutes_group, drop = TRUE))
  set.seed(6134)
  shuffled <- replicate(B, {
    team <- d$team
    for (i in groups) team[i] <- team[i][sample.int(length(i))]
    stat(team)
  })
  (1 + sum(shuffled >= stat(d$team))) / (B + 1)
}
# Then leave out each club in turn: does one club drive the result? (An earlier version also did
# this with the usual test. It was dropped because it gave the same picture and is less reliable.)
shuffle <- data.frame(left_out = "None", p = shuffle_test(q2, resid_load))
for (t in levels(q2$team)) {
  keep <- q2$team != t
  shuffle <- rbind(shuffle, data.frame(
    left_out = t, p = shuffle_test(droplevels(q2[keep, ]), resid_load[keep], B = 1999)))
}
shuffle <- shuffle[order(shuffle$left_out != "None", shuffle$p), ]
print(shuffle, digits = 2, row.names = FALSE); save_csv(shuffle, "q2_club_shuffle.csv")
num["club_p_shuffle"] <- shuffle$p[1]
num["shuffle_over_5pc"] <- sum(shuffle$p[-1] > 0.05)
# Are thirds of minutes too coarse? The same test with fifths and with eighths
for (g in c(5, 8)) {
  groups <- cut(rank(q2$mins1000, ties.method = "first"), g)
  num[paste0("club_p_shuffle_", g)] <- shuffle_test(q2, resid_load, minutes_group = groups)
}
print(num[c("club_p_shuffle", "club_p_shuffle_5", "club_p_shuffle_8")], digits = 3)
# -> p = 0.036, or 0.034 and 0.030 with finer groups of minutes, so the evidence for club
#    differences does not come from the proportional odds assumption. It is still fragile: leaving
#    out one club gives p above 0.05 for five of the 24 (Ulverton 0.11, Longton, Ferndale,
#    Grantwick and Westgate), and Stanwick is on the line. These 24 values carry a simulation
#    error of about 0.005.
# (f) Size in plain terms: chance of load 4-5, and of low load (1-2), for a defender on 2,500
# minutes, at clubs one in ten from the bottom and top of the estimated spread. Repeated with the
# spread at its upper limit.
club_range <- function(s, cut = "3|4") {
  100 * plogis(coef(m_re)[["mins1000"]] * 2.5 - coef(m_re)[[cut]] + qnorm(c(0.1, 0.9)) * s)
}
num[c("club_p10", "club_p90")] <- club_range(sd_club)
num[c("club_p10_hi", "club_p90_hi")] <- club_range(num[["re_sd_hi"]])
num[c("club_low_p10", "club_low_p90")] <- 100 - club_range(sd_club, "2|3")
num[c("club_p10", "club_p90", "club_p10_hi", "club_p90_hi", "club_low_p10", "club_low_p90")]
# -> The same defender has a 22% chance of load 4-5 at a low-load club and 36% at a high-load
#    club. At the upper limit of the club spread this would be 17% and 43%, and at the lower
#    limit no gap. His chance of load 1-2 is 38% at the low-load club and 24% at the
#    high-load club.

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

# ---- 8. Robustness ----------------------------------------------------------------------------
# Same model on different data or with clubs included. The club test is repeated each time.
robust_row <- function(label, d, resp = "load", club_test = TRUE) {
  d <- droplevels(d); d$resp <- factor(d[[resp]], ordered = TRUE)
  f <- clm(resp ~ position + mins1000, data = d); dr <- drop1(f, test = "Chisq")
  e <- function(t) c(exp(coef(f)[[t]]), exp(confint(f)[t, ]))
  fw <- e("positionFWD"); mi <- e("mins1000")
  data.frame(check = label, n = nrow(d), minutes_OR = mi[1], minutes_lo = mi[2], minutes_hi = mi[3],
             fwd_OR = fw[1], fwd_lo = fw[2], fwd_hi = fw[3],
             position_p = dr["position", "Pr(>Chi)"],
             club_p = if (club_test) anova(f, update(f, . ~ . + team))[["Pr(>Chisq)"]][2] else NA)
}
robust <- rbind(robust_row("All players", q2), robust_row("Loads 1 and 2 merged", q2, "load4"),
                robust_row("Uninjured players only", subset(q2, injured == 0)),
                robust_row("Outfield players only", subset(q2, position != "GK")))
b <- coef(m_re); s <- sqrt(diag(vcov(m_re)))[names(b)]
w <- function(t) exp(b[[t]] + c(0, -1.96, 1.96) * s[[t]])
mi <- w("mins1000"); fw <- w("positionFWD")
m_re0 <- clmm(load ~ mins1000 + (1 | team), data = q2, nAGQ = 10)
robust <- rbind(robust, data.frame(
  check = "Club random intercept", n = nrow(q2), minutes_OR = mi[1], minutes_lo = mi[2],
  minutes_hi = mi[3], fwd_OR = fw[1], fwd_lo = fw[2], fwd_hi = fw[3],
  position_p = anova(m_re0, m_re)[["Pr(>Chisq)"]][2], club_p = num[["re_p"]]))
# Clubs as fixed effects: do the player results hold when players are compared within clubs?
f <- function(t) or_row(m_club, t, t)[-1]
mi <- f("mins1000"); fw <- f("positionFWD")
robust <- rbind(robust, data.frame(
  check = "Within clubs (club fixed effects)", n = nrow(q2), minutes_OR = mi$OR,
  minutes_lo = mi$lower, minutes_hi = mi$upper, fwd_OR = fw$OR, fwd_lo = fw$lower,
  fwd_hi = fw$upper, position_p = drop1(m_club, "position", test = "Chisq")["position", "Pr(>Chi)"],
  club_p = num[["club_p"]]))
# All five characteristics kept: do the results depend on the selection in section 3?
m_all <- clm(load ~ position + mins1000 + age5 + bmi_c + prev_injuries, data = q2)
f <- function(t) or_row(m_all, t, t)[-1]
mi <- f("mins1000"); fw <- f("positionFWD")
robust <- rbind(robust, data.frame(
  check = "All five characteristics kept", n = nrow(q2), minutes_OR = mi$OR,
  minutes_lo = mi$lower, minutes_hi = mi$upper, fwd_OR = fw$OR, fwd_lo = fw$lower,
  fwd_hi = fw$upper, position_p = drop1(m_all, "position", test = "Chisq")["position", "Pr(>Chi)"],
  club_p = club_test(m_all, "")$p))
print(robust, digits = 3); save_csv(robust, "q2_robustness.csv")
# -> Minutes: odds ratio 1.99 to 2.02 in every version. Forwards: 1.85 to 2.07, always clear of
#    1. Position as a whole is borderline among uninjured players (p = 0.055, 505 players).
#    Clubs: p from 0.023 to 0.063, always close to the 5% line, so not a firm result.
#    Within clubs, the minutes and forward odds ratios barely move (1.95 and 1.88). So they are
#    not just a sign of some clubs having both more minutes and higher loads.
#    Keeping all five characteristics gives 2.03 and 1.97, with clubs at p = 0.032, so the results
#    do not come from the selection.

# ---- 9. Ashford -------------------------------------------------------------------------------
ash <- q2$team == "Ashford United"
num["ash_n"] <- sum(ash); num["ash_high"] <- sum(q2$training_load[ash] >= 4)
num["ash_high_expected"] <- sum(P[ash, 4:5])   # league pattern, same positions and minutes
num["ash_rank"] <- which(clubs$club == "Ashford United")            # 1 = lowest adjusted load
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

# How unusual are the squad's counts? Exact chances under the league pattern, adding one player at
# a time. High load (4-5) and low load (1-2) are both checked, because (d) found that clubs differ
# more clearly in who is on low load.
count_dist <- function(chances) {                  # chance of 0, 1, 2, ... players
  d <- 1
  for (x in chances) d <- c(d * (1 - x), 0) + c(0, d * x)
  d
}
high_d <- count_dist(rowSums(P[ash, 4:5])); low_d <- count_dist(rowSums(P[ash, 1:2]))
num["ash_p_as_few"] <- sum(high_d[seq_len(num[["ash_high"]] + 1)])
num["ash_low"] <- sum(q2$training_load[ash] <= 2); num["ash_low_expected"] <- sum(P[ash, 1:2])
num["ash_p_low_as_many"] <- sum(low_d[(num[["ash_low"]] + 1):length(low_d)])
# The same check for low load at every club, to see how often a gap this large turns up
low_p <- sapply(levels(q2$team), function(t) {
  i <- q2$team == t; d <- count_dist(rowSums(P[i, 1:2]))
  sum(d[(sum(q2$training_load[i] <= 2) + 1):length(d)])
})
sort(round(low_p, 3)); num["clubs_low_as_unusual"] <- sum(low_p <= num[["ash_p_low_as_many"]])
num[c("ash_low", "ash_low_expected", "ash_p_low_as_many", "clubs_low_as_unusual")]
# -> Low load is where Ashford stands out more: 10 of 25 players are on load 1-2, against 6.1
#    expected. Ten or more would happen about 6% of the time under the league pattern. That is a
#    hint, not a finding: it was checked after seeing where clubs differ, and two other clubs have
#    gaps at least as unusual.
# Does that hint depend on the model? Repeat it with position free at each cut-off (section 5), and
# with each model fitted without Ashford, so that its own loads do not shape what is expected
ash_check <- function(label, P) {                  # P: chance of each load for Ashford's players
  low <- count_dist(rowSums(P[, 1:2])); high <- count_dist(rowSums(P[, 4:5]))
  data.frame(expected_from = label, low = num[["ash_low"]], low_expected = sum(P[, 1:2]),
             p_low_as_many = sum(low[(num[["ash_low"]] + 1):length(low)]),
             high = num[["ash_high"]], high_expected = sum(P[, 4:5]),
             p_high_as_few = sum(high[seq_len(num[["ash_high"]] + 1)]))
}
ash_new <- q2[ash, c("position", "mins1000")]; others <- q2[!ash, ]
ash_checks <- rbind(
  ash_check("Main model", P[ash, ]), ash_check("Position free", P_free[ash, ]),
  ash_check("Main model, fitted without Ashford",
            predict(update(m_main, data = others), ash_new)$fit),
  ash_check("Position free, fitted without Ashford",
            predict(update(m_ppo, data = others), ash_new)$fit))
print(ash_checks, digits = 3, row.names = FALSE); save_csv(ash_checks, "q2_ashford_checks.csv")
# -> The same picture each time: 5.9 to 6.3 players expected on load 1-2 against the actual 10
#    (chance of ten or more 5% to 7%), and 9.5 to 9.7 expected on load 4-5 against 7 (17% to 19%).
#    So the hint does not come from the choice of model, but it is still only a hint.
# How large would a difference have to be to show up? Odds ratio against the average club that a
# 5% test would detect 80% of the time, from the standard error for Ashford
ash_row <- clubs[clubs$club == "Ashford United", ]
ash_se <- log(ash_row$upper / ash_row$lower) / (2 * 1.96)
num[c("ash_detect_low", "ash_detect_high")] <- exp(c(-1, 1) * (qnorm(0.975) + qnorm(0.8)) * ash_se)
num[c("ash_p_as_few", "ash_detect_low", "ash_detect_high")]
# -> Seven or fewer would happen about 19% of the time under the league pattern, so it is not
#    unusual. But 25 players show little: only an odds ratio below about 0.36 or above 2.7 would
#    be detected 80% of the time. "Not clearly different" is not "the same as other clubs".

# ---- 10. Figure: clubs compared with the average club -----------------------------------------
pdf(file.path(q2_out, "q2_clubs.pdf"), width = 2.75, height = 2.05, pointsize = 8)
par(mar = c(3.2, 0.6, 0.3, 0.4), mgp = c(1.9, 0.6, 0))
i <- seq_len(nrow(clubs))
is_ash <- clubs$club == "Ashford United"
col <- ifelse(is_ash, "#B2182B", "grey45")
plot(NA, xlim = range(clubs$lower, clubs$upper), ylim = c(0.5, nrow(clubs) + 0.5),
     log = "x", yaxt = "n", ylab = "",
     xlab = "Odds ratio for higher load, against average club", xaxt = "n")
axis(1, at = c(0.25, 0.5, 1, 2, 4), labels = c("0.25", "0.5", "1", "2", "4"))
abline(v = 1, lty = 2, col = "grey60")
segments(clubs$lower, i, clubs$upper, i, col = col, lwd = ifelse(is_ash, 1.8, 1))
points(clubs$OR, i, pch = 21, bg = "white", col = col, cex = 0.9)
points(clubs$OR_random, i, pch = 16, col = ifelse(is_ash, "#B2182B", "black"), cex = 0.7)
text(clubs$upper[is_ash], i[is_ash], "Ashford", pos = 4, col = "#B2182B", cex = 0.95, offset = 0.3)
legend("topleft", c("Each club alone", "Random intercept"), pch = c(21, 16),
       pt.cex = c(0.9, 0.7), bty = "n", cex = 0.9)
dev.off()

# ---- 11. Conclusions and limitations ----------------------------------------------------------
# 1. Minutes: 1,000 more minutes is associated with about twice the odds of a higher load
#    (2.02, 1.59 to 2.56). This holds in every check.
# 2. Position: forwards have higher odds of a higher load than defenders with the same minutes
#    (1.97, 1.30 to 2.98). This averages over an uneven pattern. What is firm is that fewer
#    forwards are on low loads (1-2). They probably also have a higher chance of load 4-5, but
#    its size depends on the model: 15 points (6 to 25) or 9 (-2 to 20). See section 5(d) and (e).
#    The raw shares in section 2, split by thirds of minutes, show the same thing with no model.
# 3. Age, body mass index and previous injuries: no clear association, but modest ones are possible.
# 4. Clubs: some evidence of differences after allowing for position and minutes. Three checked
#    tests give p = 0.036 to 0.050, but leaving out a single club can lift it to about 0.1. The
#    differences are probably small to moderate, and the data cannot say which clubs differ.
#    Knowing a player's club does not clearly improve the prediction of his load.
# For Ashford: compare players' loads with others of the same position and minutes, not with the
#    squad average. Ashford has rather more players on low loads (1-2) than their positions and
#    minutes suggest (10 against about 6, whichever model is used), so a review of loads could
#    start with those players. This is not clear evidence that its loads are unusual, and one
#    squad of 25 could only reveal a large difference. Even with position and minutes known, single
#    loads are hard to predict, so an unexpected load is a reason to ask about a player, not
#    evidence of a fault.
# Limitations:
#  - One season, observed only: minutes may shape load, load may shape minutes, or fitness both.
#  - Load is one score per player. How clubs score it is unknown, so a club difference could be
#    a difference in scoring rather than in training.
#  - About 26 players a club, so moderate club differences could be missed.
#  - Only 20 players are on load 1 and 62 are goalkeepers, so results for them are uncertain.
#  - The model was chosen and fitted on the same data, so p-values are slightly too small.

# The main results in one table, with the section each comes from
key_or <- function(result, row, section) {
  data.frame(result = result, measure = "Odds ratio", estimate = row$OR, lower = row$lower,
             upper = row$upper, p = NA, section = section)
}
key_gap <- function(i, result) {
  g <- pos_models[i, ]
  data.frame(result = result, measure = "Percentage points", estimate = g$difference,
             lower = g$lower, upper = g$upper, p = NA, section = "5(d)")
}
key_p <- function(result, name, section) {
  data.frame(result = result, measure = "p-value", estimate = NA, lower = NA, upper = NA,
             p = num[[name]], section = section)
}
fwd_rows <- function(cut) which(pos_models$position == "FWD" & pos_models$cut == cut)
key <- rbind(
  key_or("1,000 more minutes", ors[ors$effect == "minutes", ], "4"),
  key_or("Midfielders v defenders", ors[ors$effect == "MID", ], "4"),
  key_or("Forwards v defenders", ors[ors$effect == "FWD", ], "4"),
  key_or("Goalkeepers v defenders", ors[ors$effect == "GK", ], "4"),
  key_or("Five years older", ors[ors$effect == "age5", ], "4"),
  key_gap(fwd_rows("2|3")[1], "Forwards v defenders, load 3+, main model"),
  key_gap(fwd_rows("2|3")[2], "Forwards v defenders, load 3+, position free"),
  key_gap(fwd_rows("3|4")[1], "Forwards v defenders, load 4-5, main model"),
  key_gap(fwd_rows("3|4")[2], "Forwards v defenders, load 4-5, position free"),
  key_p("Clubs differ: fixed effects, simulated", "club_p_boot", "7(c)"),
  key_p("Clubs differ: random intercept, simulated", "re_p_boot", "7(c)"),
  key_p("Clubs differ: shuffled labels", "club_p_shuffle", "7(e)"),
  data.frame(result = "Spread between clubs (standard deviation)", measure = "Log odds",
             estimate = sd_club, lower = num[["re_sd_lo"]], upper = num[["re_sd_hi"]], p = NA,
             section = "7(b)"),
  key_or("Ashford v average club", ash_row, "9"))
print(key, digits = 3, row.names = FALSE); save_csv(key, "q2_key_results.csv")
save_csv(data.frame(name = names(num), value = unname(num)), "q2_numbers.csv")
print(round(num, 4))
