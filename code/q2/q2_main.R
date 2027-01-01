# =============================================================================
# q2_main.R - Question 2: training load
# Which player characteristics are associated with training load, and do clubs differ in the
# training loads they set once position and playing time are taken into account?
#
# Run from the project root: source("code/q2/q2_main.R", echo = TRUE)   (three to four minutes)
# Makes every Q2 number, table and figure in the report, saved in outputs/q2/.
# Further checks are in code/q2_original/q2_extra_checks.R. Lines starting "# ->" say what each step showed.
#
#   1 Data   2 Exploratory analysis   3 Model selection   4 Results for players
#   5 Is one odds ratio enough?   6 Goodness of fit   7 Clubs   8 Robustness   9 Ashford
#   10 Club figure   11 Conclusions and limitations
# =============================================================================
source("code/00_setup.R")
library(ordinal)                      # clm(): proportional odds model; clmm(): with random effects
q2_out <- "outputs/q2"
dir.create(q2_out, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(q2_out, name), row.names = FALSE)
num <- c()                            # single numbers quoted in the report

# ---- 1. Data ------------------------------------------------------------------
q2 <- players
q2$load     <- factor(q2$training_load, levels = 1:5, ordered = TRUE)   # 1 = low, 5 = high
q2$mins1000 <- q2$minutes_played / 1000                                 # minutes in thousands
q2$age5     <- (q2$age - 25) / 5                                        # steps of five years
q2$bmi_c    <- q2$bmi - 23
stopifnot(!anyNA(q2))
num["n"] <- nrow(q2); num["clubs"] <- nlevels(q2$team)

# ---- 2. Exploratory analysis --------------------------------------------------
# Percentages, not counts, because the groups have different sizes
q2$min_third <- cut(q2$mins1000, quantile(q2$mins1000, 0:3 / 3), include.lowest = TRUE,
                    labels = c("Lowest third", "Middle third", "Highest third"))
percent <- function(condition, group) as.vector(100 * tapply(condition, group, mean))
describe <- function(g) {
  data.frame(group = levels(g), n = as.vector(table(g)), low = percent(q2$training_load <= 2, g),
             mid = percent(q2$training_load == 3, g), high = percent(q2$training_load >= 4, g),
             mean_minutes = as.vector(tapply(q2$minutes_played, g, mean)))
}
eda <- rbind(describe(q2$position), describe(q2$min_third))
print(eda, digits = 3); save_csv(eda, "q2_eda.csv")
# -> High loads (4-5) rise with minutes. Goalkeepers have the most players on high loads but also
#    play the most minutes, and forwards play the fewest. So position and minutes must be looked
#    at together.
characteristics <- c("minutes_played", "age", "bmi", "prev_injuries")
eda_num <- data.frame(variable = characteristics, spearman_with_load = sapply(characteristics,
  function(v) cor(q2[[v]], q2$training_load, method = "spearman")))
print(eda_num, digits = 2, row.names = FALSE); save_csv(eda_num, "q2_eda_numeric.csv")
# -> Minutes has the clearest link with load (0.20). The other three are weak (below 0.07).

# Positions compared among players with similar minutes, with no model involved
pos_mins <- expand.grid(position = levels(q2$position), minutes = levels(q2$min_third),
                        stringsAsFactors = FALSE)
cell <- interaction(q2$position, q2$min_third)                          # same order as pos_mins
pos_mins$n    <- as.vector(table(cell))
pos_mins$low  <- percent(q2$training_load <= 2, cell)
pos_mins$high <- percent(q2$training_load >= 4, cell)
print(pos_mins, digits = 2); save_csv(pos_mins, "q2_eda_position_by_minutes.csv")
# -> In every third of minutes, fewer forwards than defenders are on low loads (1-2).
club_raw <- 100 * tapply(q2$training_load >= 4, q2$team, mean)
num["club_raw_min"] <- min(club_raw); num["club_raw_max"] <- max(club_raw)
# -> Before any adjustment, 18% to 60% of a club's players are on high loads.

# Supporting figure: the raw data behind the two main results
blues <- c("#DEEBF7", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C")
pos_label <- factor(q2$position, levels(q2$position),
                    c("Defender", "Midfielder", "Forward", "Goalkeeper"))
pdf(file.path(q2_out, "q2_raw_loads.pdf"), width = 7, height = 2.6, pointsize = 9)
layout(rbind(1:2, 3), heights = c(6, 1)); par(mar = c(3.4, 6.5, 1.6, 0.8), mgp = c(2.1, 0.6, 0))
for (g in list(pos_label, q2$min_third)) {
  shares <- 100 * prop.table(table(q2$load, g), 2)
  barplot(shares[, ncol(shares):1], horiz = TRUE, las = 1, col = blues, border = "white",
          xlab = "Players (%)", cex.main = 1,
          main = if (nlevels(g) == 4) "(a) By position" else "(b) By minutes played")
}
par(mar = rep(0, 4)); plot.new()
legend("center", paste("Load", 1:5), fill = blues, border = NA, horiz = TRUE, bty = "n")
dev.off()

# ---- 3. Model selection -------------------------------------------------------
# Load is ordered, but its steps may not be equal, so we use a proportional odds model.
# Backward selection from all five characteristics: at each step, drop the term with the largest
# likelihood ratio test p-value, until every p-value is below 0.05.
labels <- c(position = "Position", mins1000 = "Minutes played", age5 = "Age",
            bmi_c = "Body mass index", prev_injuries = "Previous injuries")
fit <- clm(load ~ position + mins1000 + age5 + bmi_c + prev_injuries, data = q2)
steps <- NULL
repeat {
  tests <- drop1(fit, test = "Chisq")[-1, ]
  tests <- data.frame(term = labels[rownames(tests)], LRT = tests$LRT, df = tests$Df,
                      p = tests[["Pr(>Chi)"]], action = "kept", row.names = rownames(tests))
  worst <- which.max(tests$p)
  if (tests$p[worst] < 0.05) { steps <- rbind(steps, tests); break }
  tests$action[worst] <- "dropped"; steps <- rbind(steps, tests[worst, ])
  fit <- update(fit, as.formula(paste(". ~ . -", rownames(tests)[worst])))
}
print(steps, digits = 3, row.names = FALSE); save_csv(steps, "q2_selection.csv")
m_main <- clm(load ~ position + mins1000, data = q2)                    # the final model
stopifnot(isTRUE(all.equal(as.numeric(logLik(m_main)), as.numeric(logLik(fit)))))
summary(m_main); num["aic_main"] <- AIC(m_main)
# -> Body mass index, age and previous injuries are dropped. Position and minutes are kept.

lrt_p <- function(small, big) {                    # likelihood ratio test p-value
  a <- logLik(small); b <- logLik(big)
  pchisq(as.numeric(2 * (b - a)), attr(b, "df") - attr(a, "df"), lower.tail = FALSE)
}
# Does the final model need a curve or an interaction? Each is added alone.
extra_terms <- c("I(mins1000^2)", "position:mins1000", "age5 + I(age5^2)", "position*age5",
                 "mins1000*age5")
extra <- data.frame(added = extra_terms, p = sapply(extra_terms, function(term)
  lrt_p(m_main, update(m_main, as.formula(paste(". ~ . +", term))))))
print(extra, digits = 2, row.names = FALSE); save_csv(extra, "q2_extra_terms.csv")
# -> None is needed (all p > 0.2).
num["pos_unadj_p"] <- lrt_p(clm(load ~ 1, data = q2), clm(load ~ position, data = q2))
# -> Position is not clear until minutes is allowed for (p = 0.11, then 0.009): forwards have
#    higher loads for their minutes, but play the fewest minutes, which hides it.

# ---- 4. Results for players ---------------------------------------------------
# Odds ratios for a higher load, with 95% profile likelihood intervals
odds_ratio <- function(fit, term, label = term) {
  ci <- exp(confint(fit, type = "profile")[term, ])
  data.frame(effect = label, OR = exp(coef(fit)[[term]]), lower = ci[[1]], upper = ci[[2]])
}
ors <- rbind(odds_ratio(m_main, "positionMID", "MID"), odds_ratio(m_main, "positionFWD", "FWD"),
             odds_ratio(m_main, "positionGK", "GK"), odds_ratio(m_main, "mins1000", "minutes"))
print(ors, digits = 3); save_csv(ors, "q2_odds_ratios.csv")
# -> 1,000 more minutes: about twice the odds of a higher load. Forwards: also about twice the
#    odds, against defenders with the same minutes.
dropped <- do.call(rbind, lapply(c("age5", "bmi_c", "prev_injuries"), function(term)
  odds_ratio(update(m_main, as.formula(paste(". ~ . +", term))), term, labels[[term]])))
print(dropped, digits = 3); save_csv(dropped, "q2_dropped_terms.csv")
# -> The dropped characteristics have no clear association, but modest ones are possible.

# All six position comparisons. Holm's method allows for making six.
b <- c(DEF = 0, coef(m_main)[c("positionMID", "positionFWD", "positionGK")])
V <- matrix(0, 4, 4); V[-1, -1] <- vcov(m_main)[names(b)[-1], names(b)[-1]]
pair <- t(combn(4, 2)); position <- levels(q2$position)
z <- (b[pair[, 2]] - b[pair[, 1]]) / sqrt(diag(V)[pair[, 1]] + diag(V)[pair[, 2]] - 2 * V[pair])
pos_pairs <- data.frame(comparison = paste(position[pair[, 2]], "v", position[pair[, 1]]),
                        p_holm = p.adjust(2 * pnorm(-abs(z)), "holm"))
print(pos_pairs, digits = 2); save_csv(pos_pairs, "q2_position_pairs.csv")
# -> Only forwards against defenders is clear (p = 0.008). Midfielders is borderline (0.056).

# Chance of load 4 or 5, with intervals built on the log odds scale
chance_high <- function(pos, minutes) {
  w <- setNames(numeric(length(coef(m_main))), names(coef(m_main)))
  w["3|4"] <- -1; w["mins1000"] <- minutes / 1000
  if (pos != "DEF") w[paste0("position", pos)] <- 1
  est <- sum(w * coef(m_main)); se <- sqrt(drop(w %*% vcov(m_main) %*% w))
  100 * plogis(est + c(p = 0, lower = -1.96, upper = 1.96) * se)
}
probs <- expand.grid(position = position, minutes = c(1500, 2500, 3500), stringsAsFactors = FALSE)
probs <- cbind(probs, t(mapply(chance_high, probs$position, probs$minutes)))
print(probs, digits = 2, row.names = FALSE); save_csv(probs, "q2_probabilities.csv")

# ---- 5. Is one odds ratio enough? ---------------------------------------------
# The model assumes each characteristic has the same odds ratio at every load. Test: does letting
# a term have its own odds ratio at each cut-off between loads improve the fit?
po <- nominal_test(m_main)[-1, ]
po_tests <- data.frame(data = "all", term = rownames(po), LRT = po$LRT, df = po$Df,
                       p = po[["Pr(>Chi)"]])
print(po_tests, digits = 2); save_csv(po_tests, "q2_po_tests.csv")
# -> Fine for minutes (p = 0.74), doubtful for position (p = 0.078).
m_free <- clm(load ~ mins1000, nominal = ~ position, data = q2)         # position left free
num["aic_ppo"] <- AIC(m_free)
# -> Freeing position does not improve the AIC (1718.6 against 1716.1), so the simpler model is
#    kept. But we check which position results depend on it.

# Gap from defenders at 2,500 minutes, in percentage points, from both models. The intervals come
# from 10,000 draws from the approximate normal distribution of the estimates.
draw <- function(fit) {
  set.seed(6134); rbind(coef(fit), MASS::mvrnorm(10000, coef(fit), vcov(fit)))  # row 1 = estimate
}
d_main <- draw(m_main); d_free <- draw(m_free)
chance_main <- function(pos, cut) {
  shift <- if (pos == "DEF") 0 else d_main[, paste0("position", pos)]
  100 * plogis(shift + 2.5 * d_main[, "mins1000"] - d_main[, cut])
}
chance_free <- function(pos, cut) {                # a higher threshold means lower loads
  shift <- if (pos == "DEF") 0 else d_free[, paste0(cut, ".position", pos)]
  100 * plogis(2.5 * d_free[, "mins1000"] - d_free[, paste0(cut, ".(Intercept)")] - shift)
}
gaps <- expand.grid(position = position[-1], outcome = c("Load 3 or more", "Load 4 or 5"),
                    model = c("Same odds ratio at each cut-off", "Free at each cut-off"),
                    stringsAsFactors = FALSE)
gaps <- cbind(gaps, t(mapply(function(pos, outcome, model) {
  chance <- if (model == "Free at each cut-off") chance_free else chance_main
  cut <- if (outcome == "Load 4 or 5") "3|4" else "2|3"
  gap <- chance(pos, cut) - chance("DEF", cut)
  c(difference = gap[[1]], lower = quantile(gap[-1], 0.025, names = FALSE),
    upper = quantile(gap[-1], 0.975, names = FALSE))
}, gaps$position, gaps$outcome, gaps$model, USE.NAMES = FALSE)))
print(gaps, digits = 2, row.names = FALSE); save_csv(gaps, "q2_position_by_model.csv")
# -> Firm: forwards are less often on loads 1-2 (19 points, 9 to 27). Less certain: how much more
#    often they are on loads 4-5 (15 points in the main model, 9 (-2 to 20) in the freer one).

# That pattern was noticed after looking at every cut-off, so allow for all 12 comparisons
by_cut <- expand.grid(position = position[-1], cut = names(m_main$alpha), stringsAsFactors = FALSE)
id <- paste0(by_cut$cut, ".position", by_cut$position)
by_cut$OR <- exp(-coef(m_free)[id])
by_cut$p_holm <- p.adjust(2 * pnorm(-abs(coef(m_free)[id] / sqrt(diag(vcov(m_free))[id]))), "holm")
print(by_cut, digits = 2, row.names = FALSE); save_csv(by_cut, "q2_position_by_cutoff.csv")
# -> Forwards being above low load is the only one of the 12 that stays clear.

# ---- 6. Goodness of fit -------------------------------------------------------
# Ordinal Hosmer-Lemeshow test (Fagerland and Hosmer, 2013): split players into groups by expected
# load, then compare observed and expected numbers at every load.
P <- predict(m_main, q2[c("position", "mins1000")])$fit                 # each player's chances
expected_load <- drop(P %*% 1:5)
hl_test <- function(groups) {
  g <- cut(rank(expected_load, ties.method = "first"), groups)
  observed <- unclass(table(g, q2$load)); expected <- rowsum(P, g)
  statistic <- sum((observed - expected)^2 / expected); df <- (groups - 2) * 4 + 3
  data.frame(groups, statistic, df, p = pchisq(statistic, df, lower.tail = FALSE))
}
fit_tests <- do.call(rbind, lapply(c(6, 8, 10, 12), hl_test))
print(fit_tests, digits = 3); save_csv(fit_tests, "q2_fit_tests.csv")
# -> No clear misfit, however many groups are used (p from 0.21 to 0.45).

# Residuals (actual minus expected load), averaged in bins. About 95% should be inside the bands.
residual <- q2$training_load - expected_load
bins_outside <- function(x, xlab) {
  arm::binnedplot(x, residual, nclass = 20, xlab = xlab, ylab = "Average residual", main = "",
                  col.int = "grey50")
  r <- arm::binned.resids(x, residual, nclass = 20)$binned
  sum(abs(r[, "ybar"]) > r[, "2se"])
}
pdf(file.path(q2_out, "q2_fit.pdf"), width = 7, height = 2.8, pointsize = 9)
par(mfrow = c(1, 2), mar = c(3.4, 3.4, 0.8, 0.6), mgp = c(2.1, 0.6, 0))
num["bins_out_fitted"]  <- bins_outside(expected_load, "Expected load")
num["bins_out_minutes"] <- bins_outside(q2$minutes_played, "Minutes played")
dev.off()
num[c("bins_out_fitted", "bins_out_minutes")]
# -> One bin of about 20 is outside in each plot, as chance would give, and there is no pattern.

# ---- 7. Clubs, after allowing for position and minutes ------------------------
# (a) Separate effects: each club against the average club
contrasts(q2$team) <- contr.sum(nlevels(q2$team))
m_club <- clm(load ~ position + mins1000 + team, data = q2)
anova(m_main, m_club); num["aic_club"] <- AIC(m_club)
team_terms <- grep("^team", names(coef(m_club))); C <- contr.sum(nlevels(q2$team))
est <- drop(C %*% coef(m_club)[team_terms])
se  <- sqrt(diag(C %*% vcov(m_club)[team_terms, team_terms] %*% t(C)))
clubs <- data.frame(club = levels(q2$team), OR = exp(est), lower = exp(est - 1.96 * se),
                    upper = exp(est + 1.96 * se))
# (b) Random intercept: clubs vary around an average, so extreme clubs are pulled towards it
m_re <- clmm(load ~ position + mins1000 + (1 | team), data = q2, nAGQ = 10)
summary(m_re); num["aic_re"] <- AIC(m_re)
sd_club   <- m_re$ST$team[1, 1]                                         # spread between clubs
effect    <- ranef(m_re)$team[clubs$club, 1]
effect_se <- setNames(sqrt(as.vector(m_re$condVar)), rownames(ranef(m_re)$team))[clubs$club]
clubs$OR_random <- exp(effect)
num["club_random_ci_out"] <- sum(abs(effect) > 1.96 * effect_se)
# The 95% interval for the spread includes zero if the likelihood ratio is below 3.84
num["re_sd_lo"] <- if (2 * (logLik(m_re) - logLik(m_main)) < qchisq(0.95, 1)) 0 else NA
clubs <- clubs[order(clubs$OR), ]
print(clubs, digits = 2, row.names = FALSE); save_csv(clubs, "q2_clubs.csv")
# -> AIC barely moves: 1716.1 without clubs, 1725.2 with separate effects, 1715.7 with a random
#    intercept. No club's random intercept interval excludes the average, so we cannot say WHICH
#    clubs differ.

# (c) Three tests of "clubs do not differ", each checked by simulation because 23 club terms with
# about 26 players each can make the usual p-value too small.
# Tests 1 and 2: simulate loads from the model without clubs. How often is the statistic as large?
cum_P <- t(apply(P, 1, cumsum))
simulate_loads <- function() {
  d <- q2
  d$load <- factor(1 + rowSums(runif(nrow(d)) > cum_P[, 1:4]), levels = 1:5, ordered = TRUE)
  d
}
simulated_p <- function(statistic, B) {
  set.seed(6134); simulated <- replicate(B, statistic(simulate_loads()))
  (1 + sum(simulated >= statistic(q2))) / (B + 1)
}
lr_separate <- function(d) {
  small <- clm(load ~ position + mins1000, data = d)
  as.numeric(2 * (logLik(update(small, . ~ . + team)) - logLik(small)))
}
lr_random <- function(d) {
  as.numeric(2 * (logLik(clmm(load ~ position + mins1000 + (1 | team), data = d)) -
                    logLik(clm(load ~ position + mins1000, data = d))))
}
num["club_p_boot"] <- simulated_p(lr_separate, 1999)
num["re_p_boot"]   <- simulated_p(lr_random, 499)                       # fewer, as each is slow
# Test 3 needs no proportional odds assumption: shuffle club labels among players of the same
# position and minutes third. Do real clubs differ more than shuffled ones?
shuffle_p <- function(keep, B) {
  d <- droplevels(q2[keep, ]); r <- residual[keep]
  size <- as.vector(table(d$team))                 # shuffling does not change squad sizes
  spread <- function(team) sum(rowsum(r, as.integer(team))^2 / size)
  groups <- split(seq_len(nrow(d)), interaction(d$position, d$min_third, drop = TRUE))
  set.seed(6134)
  shuffled <- replicate(B, {
    team <- d$team
    for (i in groups) team[i] <- team[i][sample.int(length(i))]
    spread(team)
  })
  (1 + sum(shuffled >= spread(d$team))) / (B + 1)
}
num["club_p_shuffle"] <- shuffle_p(rep(TRUE, nrow(q2)), 9999)
print(num[c("club_p_boot", "re_p_boot", "club_p_shuffle")], digits = 3)
# -> p = 0.050, 0.036 and 0.036: some evidence that clubs differ.
# Does one club drive this? Repeat test 3 leaving out each club in turn.
shuffle <- data.frame(left_out = c("None", levels(q2$team)), p = c(num[["club_p_shuffle"]],
  sapply(levels(q2$team), function(team) shuffle_p(q2$team != team, 1999))))
print(shuffle[order(-shuffle$p), ][1:6, ], digits = 2, row.names = FALSE)
save_csv(shuffle, "q2_club_shuffle.csv")
# -> Fragile: leaving out one club can raise p to about 0.11.

# (d) Size: chance of load 4-5 for a defender on 2,500 minutes, at clubs one in ten from the bottom
# and from the top of the estimated spread
club_range <- 100 * plogis(coef(m_re)[["mins1000"]] * 2.5 - coef(m_re)[["3|4"]] +
                             qnorm(c(0.1, 0.9)) * sd_club)
num[c("club_p10", "club_p90")] <- club_range; club_range
# -> 22% at a low-load club and 36% at a high-load one, but there may be almost no gap.

# ---- 8. Robustness ------------------------------------------------------------
# Do the player results hold on other data and in other models?
check <- function(label, fit, position_p = drop1(fit, "position", test = "Chisq")[2, "Pr(>Chi)"]) {
  # clmm (random intercept) has no profile intervals, so it uses estimate +/- 1.96 standard errors
  ci <- if (inherits(fit, "clmm")) coef(fit) + outer(sqrt(diag(vcov(fit)))[names(coef(fit))],
                                                     c(-1.96, 1.96)) else confint(fit)
  data.frame(check = label, minutes_OR = exp(coef(fit)[["mins1000"]]),
             minutes_lo = exp(ci["mins1000", 1]), minutes_hi = exp(ci["mins1000", 2]),
             fwd_OR = exp(coef(fit)[["positionFWD"]]), fwd_lo = exp(ci["positionFWD", 1]),
             fwd_hi = exp(ci["positionFWD", 2]), position_p = position_p)
}
uninjured <- subset(q2, injured == 0); outfield <- droplevels(subset(q2, position != "GK"))
merged <- q2; merged$load <- factor(pmax(q2$training_load, 2), ordered = TRUE)  # loads 1-2 as one
robust <- rbind(
  check("All players", m_main),
  check("Loads 1 and 2 merged", update(m_main, data = merged)),
  check("Uninjured players only", update(m_main, data = uninjured)),
  check("Outfield players only", update(m_main, data = outfield)),
  check("Club random intercept", m_re,
        lrt_p(clmm(load ~ mins1000 + (1 | team), data = q2, nAGQ = 10), m_re)),
  check("Within clubs (club fixed effects)", m_club),
  check("All five characteristics kept", update(m_main, . ~ . + age5 + bmi_c + prev_injuries)))
print(robust, digits = 3, row.names = FALSE); save_csv(robust, "q2_robustness.csv")
# -> Minutes: 1.95 to 2.03 every time. Forwards: always clearly above 1. Position as a whole is
#    borderline among uninjured players (p = 0.055).

# ---- 9. Ashford ---------------------------------------------------------------
# How many Ashford players would we expect on low loads (1-2), given their positions and minutes?
# chance_at_least: exact chance of k or more, adding one player at a time
chance_at_least <- function(k, chances) {
  d <- 1; for (p in chances) d <- c(d * (1 - p), 0) + c(0, d * p)
  sum(d[(k + 1):length(d)])
}
low <- q2$training_load <= 2; ash <- q2$team == "Ashford United"
num["ash_n"] <- sum(ash); num["ash_low"] <- sum(low[ash])
# Repeated with position left free, and with each model fitted without Ashford
ash_new <- q2[ash, c("position", "mins1000")]; others <- q2[!ash, ]
ash_models <- list("Main model" = m_main, "Position free" = m_free,
                   "Main model, fitted without Ashford" = update(m_main, data = others),
                   "Position free, fitted without Ashford" = update(m_free, data = others))
ash_checks <- do.call(rbind, lapply(names(ash_models), function(name) {
  chances <- rowSums(predict(ash_models[[name]], ash_new)$fit[, 1:2])
  data.frame(expected_from = name, low = sum(low[ash]), low_expected = sum(chances),
             p_low_as_many = chance_at_least(sum(low[ash]), chances))
}))
print(ash_checks, digits = 3, row.names = FALSE); save_csv(ash_checks, "q2_ashford_checks.csv")
num["ash_low_expected"] <- ash_checks$low_expected[1]
# How many clubs, Ashford included, have a count at least this unusual?
club_chance <- sapply(levels(q2$team), function(team) {
  i <- q2$team == team; chance_at_least(sum(low[i]), rowSums(P[i, 1:2]))
})
num["clubs_low_as_unusual"] <- sum(club_chance <= club_chance[["Ashford United"]])
# -> 10 of 25 players are on loads 1-2, against about 6 expected, whichever model is used. That
#    would happen about 6% of the time, and two other clubs are at least as unusual. A hint only.
# Odds ratios against the average club that a 5% test would detect 80% of the time
ash_row <- clubs[clubs$club == "Ashford United", ]
ash_se  <- log(ash_row$upper / ash_row$lower) / (2 * 1.96)
num[c("ash_detect_low", "ash_detect_high")] <- exp(c(-1, 1) * (qnorm(0.975) + qnorm(0.8)) * ash_se)
# -> With 25 players, only a large difference would show up (below about 0.36 or above 2.7).

# ---- 10. Figure in the report: clubs compared with the average club -----------
pdf(file.path(q2_out, "q2_clubs.pdf"), width = 2.75, height = 2.05, pointsize = 8)
par(mar = c(3.2, 0.6, 0.3, 0.4), mgp = c(1.9, 0.6, 0))
row <- seq_len(nrow(clubs)); is_ash <- clubs$club == "Ashford United"
col <- ifelse(is_ash, "#B2182B", "grey45")
plot(NA, xlim = range(clubs$lower, clubs$upper), ylim = c(0.5, nrow(clubs) + 0.5), log = "x",
     yaxt = "n", ylab = "", xlab = "Odds ratio for higher load, against average club", xaxt = "n")
axis(1, at = c(0.25, 0.5, 1, 2, 4), labels = c("0.25", "0.5", "1", "2", "4"))
abline(v = 1, lty = 2, col = "grey60")
segments(clubs$lower, row, clubs$upper, row, col = col, lwd = ifelse(is_ash, 1.8, 1))
points(clubs$OR, row, pch = 21, bg = "white", col = col, cex = 0.9)
points(clubs$OR_random, row, pch = 16, col = ifelse(is_ash, "#B2182B", "black"), cex = 0.7)
text(clubs$upper[is_ash], row[is_ash], "Ashford", pos = 4, col = "#B2182B", cex = 0.95,
     offset = 0.3)
legend("topleft", c("Each club alone", "Random intercept"), pch = c(21, 16),
       pt.cex = c(0.9, 0.7), bty = "n", cex = 0.9)
dev.off()
save_csv(data.frame(name = names(num), value = unname(num)), "q2_numbers.csv")

# ---- 11. Conclusions and limitations ------------------------------------------
# 1. Minutes: 1,000 more is associated with about twice the odds of a higher load (2.02, 1.59 to
#    2.56). This holds in every check.
# 2. Position: forwards have higher odds of a higher load than defenders with the same minutes
#    (1.97, 1.30 to 2.98). The firm part is that fewer are on low loads.
# 3. Age, body mass index and previous injuries: no clear association.
# 4. Clubs: some evidence of differences, but it is fragile and cannot say which clubs differ.
# Limitations: one season of observational data, so minutes may shape load, or load minutes. Clubs
# may score load differently. Each club has only about 26 players.
