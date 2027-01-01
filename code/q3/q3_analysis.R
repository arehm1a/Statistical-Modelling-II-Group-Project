# =============================================================================
# q3_analysis.R - complete analysis for Question 3
#   How are venue and opponent strength associated with Ashford's goals scored and
#   conceded, and how large is the home advantage when each opponent is used as its
#   own control?
# Run from the project root: source("code/q3/q3_analysis.R", echo = TRUE)
# Needs only data/ashford_matches.csv. Saves everything to outputs/q3/.
# Each section ends with a short conclusion. Section 12 brings them together.
# =============================================================================
library(MASS)    # glm.nb(), mvrnorm()
library(lme4)    # glmer()
set.seed(6134)   # used by the simulations in sections 6 to 10
out <- "outputs/q3"
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# Results are saved to 4 decimal places, so a rerun gives identical files
save_table <- function(d, file) {
  num <- sapply(d, is.numeric)
  d[num] <- lapply(d[num], round, 4)
  write.csv(d, file.path(out, file), row.names = FALSE)
}
key <- c()       # single numbers worth quoting are collected here
save_key <- function(...) key <<- c(key, c(...))

# ---- 1. Data ----------------------------------------------------------------
m <- read.csv("data/ashford_matches.csv")
m$match <- seq_len(nrow(m))               # row number only: the file has no dates
m$home  <- as.integer(m$home_away == "Home")
m$r5    <- (m$opponent_rank - 12) / 5     # 1 unit = 5 places lower (weaker opponent); 0 = 12th
m$gd    <- m$goals_scored - m$goals_conceded
m$band  <- cut(m$opponent_rank, c(0, 8, 16, 24), labels = c("1-8", "10-16", "17-24"))
# Every opponent is met exactly once at each venue, so venue and strength are balanced
stopifnot(!anyNA(m), all(table(m$opponent_rank, m$home) == 1))
# Conclusion: 46 matches, 23 opponents, nothing missing. Rank 9 is absent, so that is
# presumably Ashford's own position. The balance means the venue estimate cannot be
# distorted by meeting stronger teams more often at one venue.

# ---- Helper functions -------------------------------------------------------
# Rate ratio for one coefficient with a 95% profile likelihood interval
rr <- function(fit, term) {
  ci <- suppressWarnings(suppressMessages(confint(fit, term)))
  c(est = exp(coef(fit)[[term]]), lo = exp(ci[[1]]), hi = exp(ci[[2]]))
}
# Likelihood ratio test p-value for two nested models
lrt_p <- function(small, big) anova(small, big, test = "Chisq")$`Pr(>Chi)`[2]
# Pearson dispersion: about 1 if the counts vary as a Poisson model expects
pearson <- function(fit) sum(residuals(fit, "pearson")^2) / df.residual(fit)

# ---- 2. Exploratory analysis ------------------------------------------------
summarise <- function(v) data.frame(matches = length(v), total = sum(v), mean = mean(v),
                                    variance = var(v), zero = sum(v == 0), max = max(v))
responses <- c("goals_scored", "goals_conceded")
eda <- do.call(rbind, lapply(responses, function(y) do.call(rbind, lapply(c(1, 0), function(h)
  data.frame(response = y, home = h, summarise(m[[y]][m$home == h]))))))
eda
save_table(eda, "eda.csv")

# Same summary by strength band, to see whether the pattern holds within each band
cells <- expand.grid(home = c(1, 0), band = levels(m$band), response = responses, stringsAsFactors = FALSE)
eda_band <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) {
  use <- m$home == cells$home[i] & m$band == cells$band[i]
  data.frame(cells[i, c("response", "band", "home")], summarise(m[[cells$response[i]]][use]))
}))
eda_band
save_table(eda_band, "eda_by_strength.csv")

wdl <- sapply(c(home = 1, away = 0), function(h) {
  g <- m$gd[m$home == h]
  c(W = sum(g > 0), D = sum(g == 0), L = sum(g < 0))
})
wdl
top <- m$opponent_rank <= 12               # stronger half of the opponents
save_key(n = nrow(m), opponents = length(unique(m$opponent_rank)),
         home_W = wdl["W", "home"], home_D = wdl["D", "home"], home_L = wdl["L", "home"],
         away_W = wdl["W", "away"], away_D = wdl["D", "away"], away_L = wdl["L", "away"],
         n_top = length(unique(m$opponent_rank[top])),
         scored_top = mean(m$goals_scored[top]), scored_bottom = mean(m$goals_scored[!top]),
         conceded_top = mean(m$goals_conceded[top]), conceded_bottom = mean(m$goals_conceded[!top]))
# Conclusion: Ashford scored 40 goals at home and 20 away, and conceded 13 and 25. In every
# strength band the home mean is higher for goals scored and lower for goals conceded.
# The variance is larger where the mean is larger. For strength the pattern is less even: most
# goals scored come against the bottom band, and the middle band is no higher than the top.
# The 8-0 home win against the bottom club is far from every other result (the next highest
# score is 3), so it is checked in section 9.

# ---- 3. Why not a normal model ----------------------------------------------
lm_s <- lm(goals_scored ~ home + r5, m)
lm_c <- lm(goals_conceded ~ home + r5, m)
# How often would a normal model allow a negative number of goals?
away_top <- data.frame(home = 0, r5 = (1 - 12) / 5)
below_zero <- function(fit) sum(suppressWarnings(predict(fit, interval = "prediction"))[, "lwr"] < 0)
save_key(lm_neg_p = pnorm(0, predict(lm_s, away_top), sigma(lm_s)),    # away to the top club
         lm_s_below0 = below_zero(lm_s), lm_c_below0 = below_zero(lm_c),
         lm_s_shapiro = shapiro.test(rstandard(lm_s))$p.value,
         lm_c_shapiro = shapiro.test(rstandard(lm_c))$p.value)
key[c("lm_neg_p", "lm_s_below0", "lm_c_below0", "lm_s_shapiro", "lm_c_shapiro")]
# Conclusion: goals are small whole numbers whose variance changes with the mean. The normal
# model gives a 48% chance of a negative score away to the top club, and its 95% prediction
# intervals include negative goals in all 46 matches (43 for goals conceded). Residuals are
# clearly not normal for goals scored (p < 0.001). For goals conceded normality is not
# rejected (p = 0.86), so there the case rests on the type of data, not on that test. A Poisson
# model with a log link keeps expected goals positive and gives rate ratios.

# ---- 4. Separate Poisson models ---------------------------------------------
sep <- list(scored   = glm(goals_scored ~ home + r5, family = poisson, data = m),
            conceded = glm(goals_conceded ~ home + r5, family = poisson, data = m))
# Negative binomial models allow extra variation. Warnings only say that none was found.
nb  <- list(scored   = suppressWarnings(glm.nb(goals_scored ~ home + r5, data = m)),
            conceded = suppressWarnings(glm.nb(goals_conceded ~ home + r5, data = m)))
m_no8 <- subset(m, goals_scored < 8)
sep_checks <- do.call(rbind, lapply(names(sep), function(k) {
  f <- sep[[k]]
  f_no8 <- update(f, data = m_no8)
  data.frame(model = k, venue_p = lrt_p(update(f, . ~ . - home), f),
             rank_p = lrt_p(update(f, . ~ . - r5), f),
             venue_by_rank_p = lrt_p(f, update(f, . ~ . + home:r5)),
             curve_p = lrt_p(f, update(f, . ~ . + I(r5^2))),
             curve_p_no8 = lrt_p(f_no8, update(f_no8, . ~ . + I(r5^2))),
             deviance = deviance(f), df = df.residual(f), dispersion = pearson(f),
             AIC = AIC(f), AIC_negbin = AIC(nb[[k]]))
}))
sep_checks
save_table(sep_checks, "separate_models.csv")
# Conclusion: venue and strength are both needed for both responses (all p < 0.05, but only
# just for venue and goals conceded). There is no sign of an interaction. A curve for goals scored
# has p = 0.063, or 0.46 without the 8-0 win; section 5 looks at curves more closely. The negative
# binomial has an AIC about 2 higher, the cost of one unused parameter, so Poisson is kept.

# ---- 5. Joint Poisson model and model selection -------------------------------
# Two rows per match, one for goals scored and one for goals conceded. home_s and r5_s
# switch sign for goals conceded, so one coefficient describes both responses:
# goals scored are multiplied by the ratio and goals conceded are divided by it.
cols_kept <- c("match", "home", "r5", "opponent_rank", "band")
long <- rbind(data.frame(m[cols_kept], goals = m$goals_scored, side = 1),
              data.frame(m[cols_kept], goals = m$goals_conceded, side = 0))
sgn <- ifelse(long$side == 1, 1, -1)
long$home_s <- sgn * long$home
long$r5_s   <- sgn * long$r5
j_full <- glm(goals ~ side * home * r5, family = poisson, data = long)
j_main <- glm(goals ~ side * (home + r5), family = poisson, data = long)   # = the separate models
joint  <- glm(goals ~ side + home_s + r5_s, family = poisson, data = long)
step_row <- function(term, small, big) {
  a <- anova(small, big, test = "Chisq")
  data.frame(term = term, LRT = a$Deviance[2], df = a$Df[2], p = a$`Pr(>Chi)`[2])
}
selection <- rbind(
  step_row("Venue by strength", j_main, j_full),
  step_row("Separate sizes for scored and conceded", joint, j_main),
  step_row("Venue", update(joint, . ~ . - home_s), joint),
  step_row("Strength", update(joint, . ~ . - r5_s), joint),
  step_row("Curved strength, separate curves", joint, update(joint, . ~ . + side:I(r5^2) + I(r5^2))),
  # Two tests that do not assume equal sizes for scored and conceded goals
  step_row("Venue, sizes free to differ", update(j_main, . ~ . - home - side:home), j_main),
  step_row("Strength, sizes free to differ", update(j_main, . ~ . - r5 - side:r5), j_main))
selection
save_table(selection, "selection.csv")
save_key(AIC_full = AIC(j_full), AIC_main = AIC(j_main), AIC_joint = AIC(joint))

# A large p-value does not show that a term is zero, so estimate what was dropped.
# (a) How the home ratio changes for each five places lower (1 = no change)
inter <- update(joint, . ~ . + I(sgn * home * r5))
# (b) Scored ratio times conceded ratio: exactly 1 if equal and opposite
symmetry <- function(term) {
  b  <- coef(sep$scored)[[term]] + coef(sep$conceded)[[term]]
  se <- sqrt(vcov(sep$scored)[term, term] + vcov(sep$conceded)[term, term])
  exp(b + c(est = 0, lo = -1.96, hi = 1.96) * se)
}
dropped <- data.frame(quantity = c("home_ratio_change_per_five_places", "home_scored_times_conceded",
                                   "five_places_scored_times_conceded"),
                      rbind(rr(inter, "I(sgn * home * r5)"), symmetry("home"), symmetry("r5")))
dropped
save_table(dropped, "dropped_terms.csv")

# Does the way strength enters matter? Three forms with the same venue term
band_s <- model.matrix(~ band, long)[, -1] * sgn     # signed, like home_s and r5_s
log_s  <- sgn * log(long$opponent_rank)
forms  <- list(linear_rank = joint,
               log_rank    = glm(goals ~ side + home_s + log_s, family = poisson, data = long),
               three_bands = glm(goals ~ side + home_s + band_s, family = poisson, data = long))
strength_forms <- data.frame(form = names(forms), parameters = sapply(forms, function(f) length(coef(f))),
                             AIC = sapply(forms, AIC),
                             home = t(sapply(forms, rr, term = "home_s")))
strength_forms
save_table(strength_forms, "strength_forms.csv")

# Is strength curved? The 2 df test above spreads its power over two curves. Two simpler 1 df
# curves are possible: shared (more goals at both ends in matches against very strong or very weak
# clubs) and opposite (the strength ratio itself changes with rank). All three are shown, with and
# without the 8-0 win, because a match at the end of the rank scale has the most pull on a curve.
curves <- list(separate = . ~ . + side:I(r5^2) + I(r5^2), shared = . ~ . + I(r5^2),
               opposite = . ~ . + I((2 * side - 1) * r5^2))
big_match <- m$match[m$goals_scored == 8]
curve_data <- list(all = long, without_8_0 = long[long$match != big_match, ],
                   without_8_0_pair = long[long$opponent_rank != m$opponent_rank[big_match], ])
strength_curve <- do.call(rbind, lapply(names(curve_data), function(k) {
  straight <- update(joint, data = curve_data[[k]])
  do.call(rbind, lapply(names(curves), function(shape) {
    curved <- update(straight, curves[[shape]])
    data.frame(data = k, curve = shape, step_row("curve", straight, curved)[c("LRT", "df", "p")],
               AIC_change = AIC(curved) - AIC(straight),      # below 0: the curve has the lower AIC
               home_straight = exp(coef(straight)[["home_s"]]), home_curved = exp(coef(curved)[["home_s"]]))
  }))
}))
strength_curve
save_table(strength_curve, "strength_curve.csv")

# AIC and the tests above judge each model on the matches used to fit it. As a second check,
# leave out one opponent at a time (both its matches), fit to the other 22, and score the
# prediction for the matches left out. Log score = log probability given to the actual goals:
# higher (closer to 0) is better. It is shown without the 8-0 opponent too, which could dominate.
candidates <- list(no_venue_or_strength = update(joint, . ~ side), venue_only = update(joint, . ~ side + home_s),
                   strength_only = update(joint, . ~ side + r5_s), joint = joint,
                   joint_shared_curve = update(joint, curves$shared), separate = j_main,
                   separate_with_interaction = j_full)
opponents <- sort(unique(long$opponent_rank))
left_out_score <- function(fit) sapply(opponents, function(r) {
  f    <- update(fit, data = long[long$opponent_rank != r, ])
  test <- long[long$opponent_rank == r, ]
  sum(dpois(test$goals, predict(f, test, type = "response"), log = TRUE))
})
scores <- sapply(candidates, left_out_score)          # one row per opponent, one column per model
big_win <- opponents == m$opponent_rank[m$goals_scored == 8]
gain_over <- scores[, "joint"] - scores               # above 0: the joint model predicts better
# Approximate standard error of each total gain, from how much the gain varies between opponents.
# The 23 fits share most of their data, so it is only a rough guide.
gain_se <- function(g) sqrt(nrow(g)) * apply(g, 2, sd)
cross_validation <- data.frame(model = names(candidates), log_score = colSums(scores),
                               joint_better_by = colSums(gain_over), better_by_se = gain_se(gain_over),
                               joint_better_by_without_8_0_pair = colSums(gain_over[!big_win, ]),
                               opponents_joint_better = colSums(gain_over > 0))
cross_validation
save_table(cross_validation, "cross_validation.csv")
# Conclusion: the joint model with venue and linear strength is chosen. It has the lowest AIC of
# the three nested models without a curve.
# - Equal sizes: this was suggested in the group's earlier scoping of these same data, so p = 0.99
#   is not independent support. The intervals in dropped_terms.csv are wide: sizable differences
#   between scored and conceded goals cannot be ruled out, so the separate models are always shown
#   too. Venue and strength do not depend on it: letting the sizes differ, the tests give
#   p = 0.005 for venue and 0.001 for strength. Section 6 gives ratios that do not depend on it.
# - Linear strength: this is a judgement, not a clear win. A shared curve (more goals at both ends
#   of the table) has p = 0.040 and an AIC 2.2 lower. It rests on the 8-0 win: without that match
#   p = 0.20 and the AIC is higher. It was also the best of three curves tried, so p = 0.040
#   flatters it: allowing for that, p is about 0.08 (section 9). We keep the straight line because
#   one match should not set the shape. The home ratio is 1.97 for every form, because the fixtures
#   are balanced. Expected goals against the top and bottom clubs do depend on the form
#   (form_sensitivity.csv, section 10).
# - Left-out opponents: the joint model beats separate models by 2.7 (standard error 1.0) and
#   strength only by 4.8 (2.5), so sharing one ratio and including venue both look useful. The
#   gain over venue only, 5.2 (5.0), is no larger than chance variation between opponents. The
#   shared curve scores 1.2 better than the joint model, but with a standard error of 2.2, and 0.2
#   worse without the 8-0 opponent, so prediction does not settle the shape either.

# ---- 6. Rate ratios -----------------------------------------------------------
no8 <- m$match[m$goals_scored == 8]
stopifnot(length(no8) == 1)
rank8 <- m$opponent_rank[no8]
fits  <- list(scored = sep$scored, conceded = sep$conceded, joint = joint)
data_for <- function(k) if (k == "joint") long else m
home_term <- c(scored = "home", conceded = "home", joint = "home_s")
rank_term <- c(scored = "r5", conceded = "r5", joint = "r5_s")
ratio_rows <- function(k, label, d) {
  f <- update(fits[[k]], data = d)
  data.frame(model = k, data = label, term = c("home", "five_places"),
             rbind(rr(f, home_term[[k]]), rr(f, rank_term[[k]])))
}
ratios <- do.call(rbind, lapply(names(fits), function(k) {
  d <- data_for(k)
  rbind(ratio_rows(k, "all", d),
        ratio_rows(k, "without_8_0", d[d$match != no8, ]),
        ratio_rows(k, "without_8_0_pair", d[d$opponent_rank != rank8, ]))
}))
ratios
save_table(ratios, "rate_ratios.csv")

# The joint model assumes that venue has equal and opposite associations with goals scored and
# conceded, an idea that came from these same data. Do its ratios depend on that? Fit the separate
# models again, written so that each ratio splits in two: an average over scoring more and conceding
# less, and a term for the difference between them. The average needs no equal-size assumption.
free_sizes <- glm(goals ~ side + home_s + r5_s + home + r5, family = poisson, data = long)
stopifnot(all.equal(deviance(free_sizes), deviance(j_main)))
average_ratios <- data.frame(term = c("home", "five_places"),
  equal_sizes = rbind(rr(joint, "home_s"), rr(joint, "r5_s")),
  sizes_free  = rbind(rr(free_sizes, "home_s"), rr(free_sizes, "r5_s")),
  sizes_free_p = c(lrt_p(update(free_sizes, . ~ . - home_s), free_sizes),
                   lrt_p(update(free_sizes, . ~ . - r5_s), free_sizes)))
average_ratios
save_table(average_ratios, "average_ratios.csv")

# Expected goals from the joint model against the top, 12th and bottom clubs
new <- expand.grid(rank = c(1, 12, 24), home = 1:0, side = 1:0)
s   <- ifelse(new$side == 1, 1, -1)
pr  <- predict(joint, data.frame(side = new$side, home_s = s * new$home, r5_s = s * (new$rank - 12) / 5),
               se.fit = TRUE)
expected <- transform(new, mean = exp(pr$fit), lo = exp(pr$fit - 1.96 * pr$se.fit),
                      hi = exp(pr$fit + 1.96 * pr$se.fit))
expected
save_table(expected, "expected_goals.csv")

# Home advantage expressed in places of opponent strength, with a simulated 95% interval
b_sim  <- mvrnorm(100000, coef(joint), vcov(joint))
places <- 5 * c(coef(joint)[["home_s"]] / coef(joint)[["r5_s"]],
                quantile(b_sim[, "home_s"] / b_sim[, "r5_s"], c(0.025, 0.975)))
save_key(places = places[[1]], places_lo = places[[2]], places_hi = places[[3]])
places
# Conclusion: at the same opponent strength, playing at home is associated with 1.97 times the
# goals scored, and with fewer goals conceded by the same factor (95% CI 1.31 to 3.03). An
# opponent five places lower is associated with a ratio of 1.31 (1.13 to 1.52). Neither relies on
# equal sizes: with sizes free, the average home ratio is 1.96 (1.29 to 3.05) and the average for
# five places is 1.30 (1.12 to 1.52). So if the sizes do differ, the joint ratios can be read as
# averages over scoring and conceding. They say nothing about how large such a difference is. The home
# advantage is like facing a team about 13 places lower, but the interval (4 to 32) runs past
# the end of a 24-club table, so this comparison is only a rough guide.

# ---- 7. Each opponent as its own control -------------------------------------
# (a) Opponent strata: one parameter per opponent removes rank and anything else fixed about it
strata_s <- glm(goals_scored ~ home + factor(opponent_rank), family = poisson, data = m)
strata_c <- glm(goals_conceded ~ home + factor(opponent_rank), family = poisson, data = m)
H <- m[m$home == 1, ]
H <- H[order(H$opponent_rank), ]
A <- m[m$home == 0, ]
A <- A[order(A$opponent_rank), ]
stopifnot(H$opponent_rank == A$opponent_rank)
# Given each opponent's total goals, the split between venues is binomial with odds equal to
# the home ratio. This matches the strata models and also allows an exact test.
strata <- function(good, bad) {
  f     <- glm(cbind(good, bad) ~ 1, family = binomial)
  exact <- binom.test(sum(good), sum(good + bad))
  odds  <- exact$conf.int / (1 - exact$conf.int)
  c(rr(f, "(Intercept)"), exact_p = exact$p.value, exact_lo = odds[1], exact_hi = odds[2])
}
good <- H$goals_scored + A$goals_conceded   # goals in the direction of a home advantage
bad  <- A$goals_scored + H$goals_conceded   # goals against it
keep <- H$opponent_rank != rank8            # all opponents except the one beaten 8-0
own  <- data.frame(model = c("scored", "conceded", "joint", "scored_no8pair", "joint_no8pair"),
  rbind(strata(H$goals_scored, A$goals_scored), strata(H$goals_conceded, A$goals_conceded),
        strata(good, bad), strata(H$goals_scored[keep], A$goals_scored[keep]),
        strata(good[keep], bad[keep])))
own
stopifnot(all.equal(own$est[1], exp(coef(strata_s)[["home"]]), tolerance = 1e-5),
          all.equal(own$est[2], exp(coef(strata_c)[["home"]]), tolerance = 1e-5))
save_table(own, "own_control.csv")
# For goals conceded the likelihood ratio test gives p = 0.0496 and the exact test p = 0.073. Why?
# With no venue difference, each goal is equally likely to fall at either venue, so the true
# false positive rate of each test at the 5% level can be calculated without simulation.
split_p <- function(n) {                    # p-values for every possible split of n goals
  x <- 0:n
  xlogx <- function(a) ifelse(a == 0, 0, a * log(a / (n / 2)))
  data.frame(prob = dbinom(x, n, 0.5),
             lrt = pchisq(2 * (xlogx(x) + xlogx(n - x)), 1, lower.tail = FALSE),
             exact = pmin(1, 2 * pbinom(pmin(x, n - x), n, 0.5)))
}
false_positive <- function(n) with(split_p(n), c(lrt = sum(prob[lrt < 0.05]), exact = sum(prob[exact < 0.05])))
n_conceded <- sum(m$goals_conceded)
rate_n   <- false_positive(n_conceded)      # for exactly this many goals
totals   <- 10:80                           # for other totals, weighted by how likely they are
rate_avg <- drop(sapply(totals, false_positive) %*% dpois(totals, n_conceded))
save_key(n_conceded = n_conceded, lrt_false_pos = rate_n[["lrt"]], exact_false_pos = rate_n[["exact"]],
         lrt_false_pos_avg = rate_avg[["lrt"]], exact_false_pos_avg = rate_avg[["exact"]])
rbind(this_total = rate_n, average = rate_avg)
# Does the home ratio change with opponent strength, or vary between opponents?
same_ratio <- glm(cbind(good, bad) ~ 1, family = binomial)
by_rank    <- glm(cbind(good, bad) ~ H$opponent_rank, family = binomial)
save_key(own_by_rank_p = lrt_p(same_ratio, by_rank), own_dispersion = pearson(same_ratio))

# (b) Paired differences, home minus away, against the same opponent
pairs <- data.frame(rank = H$opponent_rank, home_gd = H$gd, away_gd = A$gd, difference = H$gd - A$gd)
save_table(pairs, "pairs.csv")
points_won <- function(gd) ifelse(gd > 0, 3, ifelse(gd == 0, 1, 0))
paired <- list(goal_difference = pairs$difference, scored = H$goals_scored - A$goals_scored,
               conceded = H$goals_conceded - A$goals_conceded, points = points_won(H$gd) - points_won(A$gd))
# Sign-flip test: if venue made no difference, home and away could be swapped for any opponent.
# It uses only the design, with no Poisson or normal assumption.
flips <- matrix(sample(c(-1, 1), 23 * 20000, replace = TRUE), ncol = 23)
flip_p <- function(d) (1 + sum(abs(flips %*% d) >= abs(sum(d)))) / (nrow(flips) + 1)
paired_row <- function(name, label, d) {
  tt <- t.test(d)
  data.frame(outcome = name, data = label, mean = tt$estimate[[1]], lo = tt$conf.int[1], hi = tt$conf.int[2],
             t_p = tt$p.value)
}
paired_tab <- rbind(
  do.call(rbind, lapply(names(paired), function(k) paired_row(k, "all", paired[[k]]))),
  do.call(rbind, lapply(names(paired), function(k) paired_row(k, "without_8_0_pair", paired[[k]][keep]))))
paired_tab$flip_p <- c(sapply(paired, flip_p), sapply(paired, function(d) flip_p(ifelse(keep, d, 0))))
paired_tab
save_table(paired_tab, "paired_differences.csv")
d <- pairs$difference
tt <- t.test(d)
tt8 <- t.test(d[keep])
save_key(pair_mean = tt$estimate[[1]], pair_lo = tt$conf.int[1], pair_hi = tt$conf.int[2], pair_p = tt$p.value,
         pair8_mean = tt8$estimate[[1]], pair8_lo = tt8$conf.int[1], pair8_hi = tt8$conf.int[2],
         pair_wilcox_p = wilcox.test(d, exact = FALSE)$p.value, pair_shapiro = shapiro.test(d)$p.value,
         better = sum(d > 0), same = sum(d == 0), worse = sum(d < 0),
         sign_p = binom.test(sum(d > 0), sum(d != 0))$p.value)
# Conclusion: replacing rank by a level for each opponent leaves the home ratios unchanged
# (2.00 scored, 0.52 conceded, 1.97 joint), again because of the balance. Goal difference was
# 1.39 better at home against the same opponent (0.61 to 2.17), better for 16 opponents, equal
# for 4 and worse for 3. There is no sign that the home ratio changes with rank (p = 0.82)
# or varies between opponents more than chance allows (dispersion 0.67, below 1).
# For goals conceded the evidence depends on the assumptions: the exact Poisson-based test
# gives p = 0.073, but the paired tests, which do not assume Poisson variation, give 0.020 and
# 0.032. The likelihood ratio p-value of 0.0496, and the interval that stops at 0.999, should not
# be read as passing the 5% level: with 38 goals that test has a 7.3% false positive rate (5.2% on
# average over likely totals). That 7.3% is the exact p-value again, not extra evidence: 13 of 38
# is the least extreme split the test rejects. The exact test is cautious, at 3.4%. Neither
# settles it, so we call the evidence borderline. All were run as checks, and the estimate is the same.

# ---- 8. Fit and dispersion ----------------------------------------------------
# Expected counts are small, so a chi-squared reference is unreliable. Simulate new data from
# each model instead, and REFIT the model each time, because the observed statistic also comes
# from a fitted model. Without refitting, the simulated values have the wrong centre and spread.
sim_fit <- function(fit, nsim = 5000) {
  X  <- model.matrix(fit)
  mu <- fitted(fit)
  sim <- replicate(nsim, {
    y <- rpois(length(mu), mu)
    f <- suppressWarnings(glm.fit(X, y, family = poisson()))
    sum((y - f$fitted.values)^2 / f$fitted.values) / f$df.residual
  })
  y <- fit$y
  p_low  <- mean(sim <= pearson(fit))
  p_high <- mean(sim >= pearson(fit))
  # Two-sided: we would have reported too much variation as well as too little
  c(dispersion = pearson(fit), p_low = p_low, p_high = p_high, p_two_sided = min(1, 2 * min(p_low, p_high)),
    zeros = sum(y == 0), zeros_exp = sum(dpois(0, mu)),
    outside2 = sum(abs(rstandard(fit)) > 2), n = length(y))
}
fit_checks <- data.frame(model = names(fits), t(sapply(fits, sim_fit)))
fit_checks
save_table(fit_checks, "fit_checks.csv")

# Observed and expected numbers of matches with 0, 1, 2, 3 and 4 or more goals (joint model)
mu_s <- fitted(joint)[long$side == 1]
mu_c <- fitted(joint)[long$side == 0]
count_row <- function(name, y, mu) data.frame(
  response = name, goals = c("0", "1", "2", "3", "4+"),
  observed = as.vector(table(factor(pmin(y, 4), levels = 0:4))),
  expected = c(sapply(0:3, function(g) sum(dpois(g, mu))), sum(ppois(3, mu, lower.tail = FALSE))))
fit_counts <- rbind(count_row("goals_scored", m$goals_scored, mu_s),
                    count_row("goals_conceded", m$goals_conceded, mu_c))
fit_counts
save_table(fit_counts, "fit_counts.csv")

# Chances of a win, draw and defeat, treating goals scored and conceded as independent
outcome <- function(mu_for, mu_against) {
  p <- outer(dpois(0:30, mu_for), dpois(0:30, mu_against))   # rows: scored, columns: conceded
  c(win = sum(p[lower.tri(p)]), draw = sum(diag(p)), defeat = sum(p[upper.tri(p)]))
}
season <- rowSums(mapply(outcome, mu_s, mu_c))
# Is that independence reasonable? Correlate what the models leave unexplained in each match
resid_cor <- cor.test(residuals(sep$scored, "pearson"), residuals(sep$conceded, "pearson"))
# Do two matches against one opponent resemble each other beyond rank? Random intercept check
re <- suppressMessages(glmer(goals ~ side + home_s + r5_s + (1 | opponent_rank), family = poisson, data = long))
re_lrt <- max(0, 2 * (as.numeric(logLik(re)) - as.numeric(logLik(joint))))
save_key(exp_W = season[["win"]], exp_D = season[["draw"]], exp_L = season[["defeat"]],
         resid_cor = resid_cor$estimate[[1]], resid_cor_lo = resid_cor$conf.int[1],
         resid_cor_hi = resid_cor$conf.int[2],
         opponent_variance = as.numeric(VarCorr(re)$opponent_rank),
         opponent_p = 0.5 * pchisq(re_lrt, 1, lower.tail = FALSE),   # variance cannot be below 0, so halved
         re_home = exp(fixef(re)[["home_s"]]))
key[c("exp_W", "exp_D", "exp_L", "resid_cor", "resid_cor_lo", "resid_cor_hi", "opponent_variance", "opponent_p")]
# Conclusion: goals scored vary as a Poisson model expects (dispersion 0.99). Goals conceded
# vary less (0.57, two-sided p = 0.007), mainly through more matches with exactly one goal
# conceded than expected (22 against 14.8). The joint model is a little low (0.77,
# two-sided p = 0.08), and section 9 shows that the 8-0 win hides part of this.
# Too little variation makes Poisson intervals too wide rather than too narrow. The joint model
# expects 21.6 wins, 11.7 draws and 12.7 defeats; Ashford had 22, 11 and 13. Goals scored and
# conceded in a match are almost uncorrelated once venue and strength are allowed for (0.03,
# -0.26 to 0.32), and opponents add little beyond rank (p = 0.29).

# ---- 9. Influence and robustness ----------------------------------------------
cook <- lapply(fits, cooks.distance)
# How surprising is a score of 8 or more: in that match, and in any of the 46 matches?
save_key(cook8 = cook$scored[[no8]], cook_next = sort(cook$scored, decreasing = TRUE)[[2]],
         cook_joint8 = cook$joint[[which(long$match == no8 & long$side == 1)]],
         rank8 = rank8, mu8 = mu_s[[no8]], p8 = ppois(7, mu_s[[no8]], lower.tail = FALSE),
         p8_any = 1 - prod(ppois(7, mu_s)))
key[c("cook8", "cook_next", "cook_joint8", "mu8", "p8", "p8_any")]

# Leave out each opponent in turn (both its matches, which keeps the design balanced)
leave_out <- function(k, r) {
  d <- data_for(k)
  f <- update(fits[[k]], data = d[d$opponent_rank != r, ])
  data.frame(model = k, rank_left_out = r, home = t(rr(f, home_term[[k]])),
             five_places = t(rr(f, rank_term[[k]])))
}
influence <- do.call(rbind, lapply(names(fits), function(k)
  do.call(rbind, lapply(H$opponent_rank, function(r) leave_out(k, r)))))
save_table(influence, "leave_one_opponent_out.csv")
influence_range <- aggregate(cbind(home.est, home.lo, home.hi, five_places.est, five_places.lo, five_places.hi) ~ model,
                             influence, function(v) round(range(v), 3))
influence_range
# Number of the 23 refits whose interval includes 1
includes_1 <- aggregate(cbind(home = home.lo < 1 & home.hi > 1, five_places = five_places.lo < 1 & five_places.hi > 1) ~ model,
                        influence, sum)
includes_1
range_table <- do.call(data.frame, influence_range)       # one column per lowest and highest value
names(range_table) <- sub("\\.1$", ".min", sub("\\.2$", ".max", names(range_table)))
save_table(cbind(range_table, home_includes_1 = includes_1$home, five_places_includes_1 = includes_1$five_places),
           "influence_range.csv")

# The same ratios with intervals that rely on different assumptions
quasi <- function(fit, term) {             # uses the estimated dispersion instead of 1
  f <- update(fit, family = quasipoisson)
  exp(coef(f)[[term]] + c(est = 0, lo = -1, hi = 1) * qt(0.975, df.residual(f)) * sqrt(vcov(f)[term, term]))
}
wald <- function(fit, term) exp(coef(fit)[[term]] + c(est = 0, lo = -1.96, hi = 1.96) * sqrt(vcov(fit)[term, term]))
# Resample whole opponents and refit: allows for any dispersion and for dependence within a
# match or between the two matches against the same opponent
boot <- function(k, B = 2000) {
  d <- data_for(k)
  X <- model.matrix(fits[[k]])
  y <- fits[[k]]$y
  rows <- split(seq_len(nrow(d)), d$opponent_rank)
  b <- replicate(B, {
    i <- unlist(rows[sample(length(rows), replace = TRUE)])
    suppressWarnings(glm.fit(X[i, ], y[i], family = poisson()))$coefficients[c(home_term[[k]], rank_term[[k]])]
  })
  exp(apply(b, 1, quantile, c(0.025, 0.975)))
}
intervals <- do.call(rbind, lapply(names(fits), function(k) {
  b <- boot(k)
  do.call(rbind, lapply(c(home_term[[k]], rank_term[[k]]), function(term) {
    est <- exp(coef(fits[[k]])[[term]])
    data.frame(model = k, term = if (term == home_term[[k]]) "home" else "five_places",
               method = c("profile", "wald", "quasi_poisson", "resample_opponents"),
               rbind(rr(fits[[k]], term), wald(fits[[k]], term), quasi(fits[[k]], term),
                     c(est, b[1, term], b[2, term])))
  }))
}))
intervals
save_table(intervals, "interval_methods.csv")
pick <- function(k, method) intervals[intervals$model == k & intervals$term == "home" & intervals$method == method, ]
save_key(quasi_c = pick("conceded", "quasi_poisson")$est, quasi_c_lo = pick("conceded", "quasi_poisson")$lo,
         quasi_c_hi = pick("conceded", "quasi_poisson")$hi,
         wald_c_lo = pick("conceded", "wald")$lo, wald_c_hi = pick("conceded", "wald")$hi,
         boot_lo = pick("joint", "resample_opponents")$lo, boot_hi = pick("joint", "resample_opponents")$hi)

# Shuffle test for strength, the counterpart of the sign-flip test for venue. If strength did not
# matter, any opponent could have had any rank. Shuffle the ranks between opponents, keeping both
# matches against an opponent together. No Poisson assumption is needed. The statistic is
# total goals times rank, summed: with balanced fixtures it carries all the model uses about rank.
opponent_goals <- cbind(scored = H$goals_scored + A$goals_scored, conceded = H$goals_conceded + A$goals_conceded)
opponent_goals <- cbind(opponent_goals, joint = opponent_goals[, "scored"] - opponent_goals[, "conceded"])
shuffle_p <- function(goals, rank, nsim = 20000) {
  centred  <- rank - mean(rank)
  shuffled <- replicate(nsim, sample(centred))
  sapply(colnames(goals), function(k) {
    observed <- abs(sum(goals[, k] * centred))
    (1 + sum(abs(colSums(goals[, k] * shuffled)) >= observed - 1e-9)) / (nsim + 1)
  })
}
strength_tests <- data.frame(model = names(fits),
  model_p = c(sep_checks$rank_p, selection$p[selection$term == "Strength"]),
  shuffle_p = shuffle_p(opponent_goals, H$opponent_rank),
  shuffle_p_without_8_0_pair = shuffle_p(opponent_goals[keep, ], H$opponent_rank[keep]))
strength_tests
save_table(strength_tests, "strength_tests.csv")

# Does the 8-0 win hide low variation elsewhere? Drop the count with the largest squared residual
# and refit. Dropping the largest usually lowers the dispersion, so each simulated data set has
# its own largest one dropped too. Comparing with untrimmed simulations would be unfair.
trimmed_dispersion <- function(X, y) {
  sq_resid <- function(f, y) (y - f$fitted.values)^2 / f$fitted.values
  drop_row <- which.max(sq_resid(suppressWarnings(glm.fit(X, y, family = poisson())), y))
  f <- suppressWarnings(glm.fit(X[-drop_row, ], y[-drop_row], family = poisson()))
  c(dispersion = sum(sq_resid(f, y[-drop_row])) / f$df.residual, dropped = y[[drop_row]])
}
trimmed <- do.call(rbind, lapply(names(fits), function(k) {
  X   <- model.matrix(fits[[k]])
  mu  <- fitted(fits[[k]])
  obs <- trimmed_dispersion(X, fits[[k]]$y)
  sim <- replicate(5000, trimmed_dispersion(X, rpois(length(mu), mu))[["dispersion"]])
  p_low <- mean(sim <= obs[["dispersion"]])
  data.frame(model = k, goals_in_dropped_count = obs[["dropped"]], dispersion = obs[["dispersion"]],
             simulated_mean = mean(sim), p_low = p_low, p_two_sided = min(1, 2 * min(p_low, 1 - p_low)))
}))
trimmed
save_table(trimmed, "dispersion_trimmed.csv")

# Final rank includes each opponent's two matches against Ashford: beating Ashford adds points and
# can lift a club's rank, so rank and these goals are linked by construction. How much of the
# strength association could that explain? Take the points won against Ashford out of each rank. The
# league's points are not in the data, so the points separating neighbouring clubs are an assumption.
# A smaller gap means a larger correction. "None" is the rank as given.
points_taken <- points_won(-H$gd) + points_won(-A$gd)     # by each opponent, over its two matches
# Ashford's own points limit how small the gap can be. If Ashford were 9th, the 8 clubs above have at
# least as many points, and the league total is 3 per match less 1 per draw. That caps the average
# of the 15 clubs below, who are 8 places lower on average (assumes 3 points for a win). Dividing by
# 8 gives the smallest gap if clubs are evenly spaced. Uneven tables are tried further down.
ashford_rank   <- setdiff(1:24, m$opponent_rank)
ashford_points <- sum(points_won(m$gd))
smallest_gap <- function(draw_share) {
  league_total <- 24 * 23 * (3 - draw_share)
  below <- 24 - ashford_rank                              # number of clubs below Ashford
  most_below <- (league_total - ashford_rank * ashford_points) / below
  (ashford_points - most_below) / ((below + 1) / 2)
}
save_key(ashford_rank = ashford_rank, ashford_points = ashford_points,
         gap_below_no_draws = smallest_gap(0), gap_below_ashford_draws = smallest_gap(mean(m$gd == 0)))
key[c("gap_below_no_draws", "gap_below_ashford_draws")]
# The limit says nothing about clubs above Ashford, so the gap may differ above and below 9th place.
# The last two rows take the smallest gaps below 9th, with clubs above only 1 point apart.
gaps <- data.frame(above = c(Inf, 3, 2, 1.5, 1, 1, 1),
                   below = c(Inf, 3, 2, 1.5, 1, smallest_gap(mean(m$gd == 0)), smallest_gap(0)))
rank_less_points <- function(above, below) {              # rank after losing the points taken
  if (is.infinite(above)) return(H$opponent_rank)
  gap_at <- function(ahead) ifelse(ahead > 0, above, below)
  places_ahead <- ashford_rank - H$opponent_rank          # places above Ashford, negative if below
  points_ahead <- places_ahead * gap_at(places_ahead) - points_taken
  ashford_rank - points_ahead / gap_at(points_ahead)
}
rank_without_ashford <- do.call(rbind, lapply(seq_len(nrow(gaps)), function(i) {
  corrected <- rank_less_points(gaps$above[i], gaps$below[i])
  corrected <- (corrected - mean(corrected)) / 5          # per five places, like r5
  each_row  <- corrected[match(long$opponent_rank, H$opponent_rank)]
  gap_label <- function(g) if (is.finite(g)) round(g, 2) else "none"
  do.call(rbind, lapply(names(fits), function(k) {
    d <- data_for(k)
    if (k == "joint") d$r5_s <- sgn * each_row else d$r5 <- each_row[long$side == 1]
    f <- update(fits[[k]], data = d)
    data.frame(gap_above_9th = gap_label(gaps$above[i]), gap_below_9th = gap_label(gaps$below[i]), model = k,
               home = rr(f, home_term[[k]])[["est"]], five_places = t(rr(f, rank_term[[k]])),
               strength_p = lrt_p(update(f, as.formula(paste(". ~ . -", rank_term[[k]]))), f))
  }))
}))
rank_without_ashford
save_table(rank_without_ashford, "rank_without_ashford.csv")

# Section 5 tried three curves for strength and the best had p = 0.040. How often would the best of
# three do that well if the straight line were true? Simulate from the joint model and compare the
# smallest of the three p-values each time.
line_X  <- model.matrix(joint)
curve_X <- lapply(curves, function(shape) model.matrix(update(joint, shape)))
curve_df <- sapply(curve_X, ncol) - ncol(line_X)
smallest_p <- function(y) {
  dev <- function(X) suppressWarnings(glm.fit(X, y, family = poisson()))$deviance
  min(pchisq(dev(line_X) - sapply(curve_X, dev), curve_df, lower.tail = FALSE))
}
best_curve <- replicate(5000, smallest_p(rpois(nrow(long), fitted(joint))))
save_key(curve_best_p = smallest_p(joint$y), curve_best_p_adjusted = mean(best_curve <= smallest_p(joint$y)))
key[c("curve_best_p", "curve_best_p_adjusted")]

# The gaps above are even on each side of Ashford, but real tables bunch up, and clubs level on points
# change places most easily. So make random league tables with uneven gaps, all with Ashford 9th on 77
# points and a possible league total. Take away the points won against Ashford, rank the clubs again
# and refit. 'evenness' is the shape of the gamma distribution the gaps come from: 0.3 gives tight
# clusters with large jumps between them, 5 gives fairly even gaps.
n_below <- 24 - ashford_rank
random_table <- function(evenness) {                      # points for the 23 opponents, best first
  repeat {
    lead  <- cumsum(rgamma(ashford_rank - 1, evenness))   # points ahead of Ashford, 8th place up to 1st
    lead  <- rev(lead) / max(lead) * runif(1, 8, 30)      # champions 8 to 30 points ahead (assumed)
    drop  <- cumsum(rgamma(n_below, evenness))            # points behind Ashford, 10th down to 24th
    total <- 24 * 23 * (3 - runif(1, 0, 0.3))             # between 0% and 30% of matches drawn
    drop  <- drop * (24 * ashford_points + sum(lead) - total) / sum(drop)   # makes the total add up
    if (max(drop) <= ashford_points - max(points_taken)) return(ashford_points + c(lead, -drop))
  }
}
refit_rank <- function(k, new_rank) {                     # strength ratio and Wald interval
  x <- (new_rank - mean(new_rank)) / 5
  x <- x[match(data_for(k)$opponent_rank, H$opponent_rank)]
  X <- model.matrix(fits[[k]])
  X[, rank_term[[k]]] <- if (k == "joint") sgn * x else x
  f  <- glm.fit(X, fits[[k]]$y, family = poisson())
  se <- sqrt(diag(chol2inv(f$qr$qr))[match(rank_term[[k]], colnames(X))])
  exp(f$coefficients[[rank_term[[k]]]] + c(est = 0, lo = -1.96, hi = 1.96) * se)
}
stopifnot(all.equal(refit_rank("joint", H$opponent_rank), wald(joint, "r5_s"), tolerance = 1e-4))
# The new order is written with the original rank values (1 to 24 without Ashford's 9). Ranks of 1 to 23
# would make each place count for slightly more, so the ratios could not be compared with 1.31.
new_rank_values <- function(points_left) approx(seq_along(H$opponent_rank), H$opponent_rank, rank(-points_left))$y
stopifnot(new_rank_values(23:1) == H$opponent_rank)       # same order gives the same ranks
# The Poisson interval is too wide for goals conceded, which vary little (section 8). So the shuffle
# test, the strength test quoted in main_results.csv, is applied to every new ranking as well.
shuffles <- replicate(5000, sample(23))
shuffle_p_each <- function(goals, ranks) {                # one p-value per column of ranks
  centred  <- sweep(ranks, 2, colMeans(ranks))
  observed <- abs(colSums(goals * centred))
  shuffled <- abs(crossprod(matrix(goals[shuffles], nrow = 23), centred))   # shuffles by tables
  (1 + colSums(sweep(shuffled, 2, observed - 1e-9, ">="))) / (ncol(shuffles) + 1)
}
rank_random_tables <- do.call(rbind, lapply(c(0.3, 1, 5), function(evenness) {
  new_ranks <- replicate(1000, new_rank_values(random_table(evenness) - points_taken))
  do.call(rbind, lapply(names(fits), function(k) {
    b <- apply(new_ranks, 2, function(x) refit_rank(k, x))
    p <- shuffle_p_each(opponent_goals[, k], new_ranks)
    data.frame(evenness = evenness, model = k, median = median(b["est", ]),
               low = quantile(b["est", ], 0.025), high = quantile(b["est", ], 0.975),   # middle 95% of tables
               interval_excludes_none = mean(b["lo", ] > 1 | b["hi", ] < 1),
               shuffle_p_median = median(p), shuffle_p_below_0.05 = mean(p < 0.05), row.names = NULL)
  }))
}))
rank_random_tables
save_table(rank_random_tables, "rank_random_tables.csv")

# Conclusion: low variation is clearer once the 8-0 win is set aside. The joint dispersion falls to
# 0.67, where 0.92 is expected after dropping the worst-fitting count (two-sided p = 0.023). So the
# joint model's Poisson intervals are, if anything, too wide. We keep them as the cautious choice.
#
# The 8-0 win is the only highly influential match (Cook's distance 0.64; the next is
# 0.08). The model gives a 1% chance of eight or more goals in that match and 4% in any match
# of the season, so it is unusual but not impossible. Nothing suggests an error, so it stays in.
# - Joint home ratio: stays between 1.87 and 2.10 whichever opponent is left out, and its
#   interval never includes 1. Every interval method agrees. This is the most robust result.
# - Goals scored: the home ratio keeps an interval above 1 whichever opponent is left out. It
#   includes 1 (0.98 to 3.03) if only the 8-0 match is dropped, which also breaks the balance.
#   The strength ratio leans on that opponent: 1.31 with it, 1.13 (0.92 to 1.40) without.
#   Resampling opponents gives an interval that includes 1 even with it (0.96 to 1.75).
# - Strength without assuming Poisson: the shuffle test supports it for the joint model (p = 0.001,
#   or 0.008 without the 8-0 opponent) and for goals conceded (0.008 and 0.011). For goals scored
#   it is 0.030, but 0.21 without that opponent, so that association is not established alone.
# - Rank includes results against Ashford: taking those points out changes the joint strength ratio
#   little. If Ashford (77 points) were 9th and clubs were evenly spaced, those below would be at least
#   1.6 points apart even in a league with no draws, or 2.7 if the league drew as often as Ashford did.
#   With those gaps and clubs above only 1 point apart, the joint ratio is 1.29 (1.09 to 1.53) or 1.31
#   (1.10 to 1.55). Real tables are uneven, so random ones were tried too (rank_random_tables.csv). In
#   the middle 95% of tables the joint ratio is 1.23 to 1.30, or 1.18 to 1.29 when clubs are tightly
#   bunched. It has an interval above 1 in at least 99% of them, and a shuffle p below 0.05 in 95% or more.
#   Taken alone, neither outcome is secure, and which looks weaker depends on the method. The Poisson
#   interval excludes 1 in 92% to 100% of tables for goals scored and 29% to 75% for goals conceded. The
#   shuffle test has p below 0.05 in only 18% to 65% for goals scored, but 74% to 98% for goals conceded.
#   For goals conceded we give the shuffle test more weight, because their low variation makes the
#   Poisson interval too wide. For goals scored the shuffle test agrees with the check without the 8-0
#   opponent. These percentages describe the tables we made up, not the chance that an association
#   exists. The home ratio cannot change: fixtures are balanced.
# - Curved strength: allowing for the choice of the best of three curves, p is 0.08, not 0.040.
#   This supports calling the shape unsettled, and keeping the straight line as a judgement.
# - Goals conceded: the interval is so close to 1 that leaving out any one of 15 of the 23
#   opponents, or using a Wald interval, makes it include 1. Methods that allow for the low
#   dispersion give intervals clearly below 1. The estimate is stable (0.48 to 0.59); the strength
#   of evidence is not.

# ---- 10. What 46 matches can and cannot show ------------------------------------
# For a given true home ratio, how often would each response alone show a venue association at
# the 5% level? With balanced fixtures the likelihood ratio test depends only on the total goals
# at home and away, so the chance can be added up exactly, with the expected season total held
# at the observed one. Using only the estimated ratio would be circular (it would restate the
# p-value), so a range of ratios is used, including both ends of the joint model's interval.
power <- function(ratio, total) {
  grid  <- expand.grid(x = 0:150, y = 0:150)
  half  <- (grid$x + grid$y) / 2
  xlogx <- function(a, b) ifelse(a == 0, 0, a * log(a / b))
  reject <- 2 * (xlogx(grid$x, half) + xlogx(grid$y, half)) > qchisq(0.95, 1)
  sum((dpois(grid$x, total * ratio / (1 + ratio)) * dpois(grid$y, total / (1 + ratio)))[reject])
}
totals_seen <- c(scored = sum(m$goals_scored), conceded = sum(m$goals_conceded))
joint_home  <- rr(joint, "home_s")
power_table <- data.frame(ratio = c(joint_home[["lo"]], 1.5, joint_home[["est"]], 2.5, joint_home[["hi"]]))
for (k in names(totals_seen)) power_table[[k]] <- sapply(power_table$ratio, power, total = totals_seen[[k]])
power_table
save_table(power_table, "power.csv")
# Smallest true ratio that each response alone would detect 80% of the time
ratio_80 <- sapply(totals_seen, function(n) uniroot(function(r) power(r, n) - 0.8, c(1.2, 6))$root)
save_key(power_scored = power_table$scored[3], power_conceded = power_table$conceded[3],
         ratio_80_scored = ratio_80[["scored"]], ratio_80_conceded = ratio_80[["conceded"]])
ratio_80

# What the joint model expects for one match, by opponent and venue
chances <- expand.grid(rank = c(1, 12, 24), home = 1:0)
mean_goals <- function(side_value) sapply(seq_len(nrow(chances)), function(i)
  expected$mean[expected$rank == chances$rank[i] & expected$home == chances$home[i] & expected$side == side_value])
chances <- cbind(chances, t(mapply(outcome, mean_goals(1), mean_goals(0))))
chances$points <- 3 * chances$win + chances$draw
# 95% intervals: repeat the calculation for 4000 of the coefficient sets simulated in section 6.
# They cover uncertainty in the expected goals, not the luck within a single match.
sim_goals <- function(b, rank, home) {          # expected goals for and against, one per simulation
  effect <- b[, "home_s"] * home + b[, "r5_s"] * (rank - 12) / 5
  list(scored = exp(b[, "(Intercept)"] + b[, "side"] + effect), conceded = exp(b[, "(Intercept)"] - effect))
}
add_up <- function(values, f) Reduce(`+`, lapply(values, f))
sim_outcome <- function(b, rank, home) {        # same chances as outcome(), for all simulations at once
  g <- sim_goals(b, rank, home)
  win  <- add_up(1:30, function(k) dpois(k, g$scored) * ppois(k - 1, g$conceded))
  draw <- add_up(0:30, function(k) dpois(k, g$scored) * dpois(k, g$conceded))
  cbind(win = win, draw = draw, points = 3 * win + draw)
}
b_few <- b_sim[1:4000, ]
b_hat <- t(coef(joint))                         # the estimates themselves, as a one-row matrix
limits <- function(x) quantile(x, c(0.025, 0.975), names = FALSE)
chance_ci <- t(sapply(seq_len(nrow(chances)), function(i) {
  o <- sim_outcome(b_few, chances$rank[i], chances$home[i])
  c(win = limits(o[, "win"]), points = limits(o[, "points"]))
}))
colnames(chance_ci) <- c("win_lo", "win_hi", "points_lo", "points_hi")
chances <- cbind(chances, chance_ci)
# Check that the fast version agrees with outcome()
stopifnot(all.equal(chances$points, mapply(function(r, h) sim_outcome(b_hat, r, h)[, "points"][[1]],
                                           chances$rank, chances$home), tolerance = 1e-6))
chances
save_table(chances, "match_chances.csv")

# Do these chances depend on how strength enters, or on the 8-0 win? Venue ratios do not change
# with the form of strength, but expected goals at the ends of the table can.
alternatives <- list(linear = joint, shared_curve = update(joint, curves$shared), log_rank = forms$log_rank,
                     linear_without_8_0_pair = update(joint, data = long[long$opponent_rank != rank8, ]))
form_sensitivity <- do.call(rbind, lapply(names(alternatives), function(k) {
  goals_at <- function(side) {
    z <- 2 * side - 1
    predict(alternatives[[k]], data.frame(side = side, home_s = z * chances$home, r5_s = z * (chances$rank - 12) / 5,
      r5 = (chances$rank - 12) / 5, log_s = z * log(chances$rank)), type = "response")
  }
  o <- t(mapply(outcome, goals_at(1), goals_at(0)))
  data.frame(model = k, chances[c("rank", "home")], scored = goals_at(1), conceded = goals_at(0),
             win = o[, "win"], points = 3 * o[, "win"] + o[, "draw"])
}))
form_sensitivity
save_table(form_sensitivity, "form_sensitivity.csv")

# Home minus away against the same opponent: win chance against the 12th club, and expected
# points averaged over the 23 opponents. The second can be set beside the observed 1.00.
win_gain <- function(b) sim_outcome(b, 12, 1)[, "win"] - sim_outcome(b, 12, 0)[, "win"]
points_gain <- function(b) add_up(opponents, function(r)
  sim_outcome(b, r, 1)[, "points"] - sim_outcome(b, r, 0)[, "points"]) / length(opponents)
win_ci    <- limits(win_gain(b_few))
points_ci <- limits(points_gain(b_few))
save_key(win_gain12 = win_gain(b_hat)[[1]], win_gain12_lo = win_ci[1], win_gain12_hi = win_ci[2],
         points_gain = points_gain(b_hat)[[1]], points_gain_lo = points_ci[1], points_gain_hi = points_ci[2])

# Home advantage in goals: how much better the expected goal difference is at home. The ratio is
# the same for every opponent, but the number of goals it amounts to depends on expected goals.
goals_gain <- function(b, rank) {
  h <- sim_goals(b, rank, 1)
  a <- sim_goals(b, rank, 0)
  (h$scored - h$conceded) - (a$scored - a$conceded)
}
mean_goals_gain <- function(b) add_up(opponents, function(r) goals_gain(b, r)) / length(opponents)
gain_row <- function(label, f) data.frame(opponent = label, est = f(b_hat)[[1]],
                                          lo = limits(f(b_few))[1], hi = limits(f(b_few))[2])
goal_advantage <- rbind(
  do.call(rbind, lapply(c(1, 12, 24), function(r) gain_row(paste("rank", r), function(b) goals_gain(b, r)))),
  gain_row("mean of 23 opponents", mean_goals_gain),
  data.frame(opponent = "observed paired mean", est = tt$estimate[[1]], lo = tt$conf.int[1], hi = tt$conf.int[2]))
goal_advantage
save_table(goal_advantage, "home_advantage_goals.csv")
save_key(home_points = sum(points_won(H$gd)), away_points = sum(points_won(A$gd)))
round(key, 4)
save_table(data.frame(name = names(key), value = unname(key)), "key_numbers.csv")
# Conclusion: goals conceded alone (38 goals) would show a venue association at the 5% level 13% of
# the time if the true ratio were 1.31, 54% if it were 1.97 and 90% if it were 3.03. It reaches 80%
# only for ratios of about 2.6 or more, and goals scored alone for about 2.1 or more. So a borderline
# result for goals conceded cannot tell a modest association from none. That is a limit of the
# data, not evidence for or against venue. These chances assume Poisson variation.
# Against a mid-table opponent (12th) the model gives a 63% chance of a win at home (47% to 76%)
# and 27% away (16% to 42%), a gap of 36 percentage points (14 to 54). Ashford took 50 points
# at home and 27 away: 1.00 more per opponent (0.21 to 1.79). The model, which never saw
# points, expects 0.91 more (0.34 to 1.40), so the two agree. In goals, the model's home advantage is 1.4
# against the top club, 1.3 against the 12th and 1.7 against the bottom one, with wide intervals
# (home_advantage_goals.csv). So one ratio for all opponents also means a similar advantage in
# goals. Its mean, 1.39 (0.54 to 2.30), equals the paired mean because the fixtures are balanced.
# That match is arithmetic, not a check of the model, but the two intervals can be compared: they
# rest on different assumptions and are similar. The chances describe this
# season's fitted pattern, so they are not forecasts.
# Other forms of strength, or leaving out the 8-0 opponent, move the win chance against the 12th club
# only to 56-69% at home and 25-33% away. Expected goals at home to the bottom club range much more,
# from 2.2 to 4.1, so figures for the ends of the table should be quoted with care.

# ---- 11. Figures ------------------------------------------------------------------
cols <- c(home = "#b2182b", away = "#2166ac")

# Exploratory figure: how often each number of goals occurred, and goals against opponent rank.
# Lines are the separate Poisson models. Home and away points are shifted apart.
png(file.path(out, "eda.png"), width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), las = 1, mgp = c(2.3, 0.7, 0))
titles <- c(goals_scored = "Goals scored", goals_conceded = "Goals conceded")
for (y in responses) {
  counts <- sapply(c(1, 0), function(h) table(factor(m[[y]][m$home == h], levels = 0:8)))
  barplot(t(counts), beside = TRUE, col = cols, border = NA, ylim = c(0, 13), names.arg = 0:8,
          xlab = "Goals in the match", ylab = "Matches", main = titles[[y]])
  legend("topright", c("Home", "Away"), fill = cols, border = NA, bty = "n")
}
rank_grid <- seq(1, 24, 0.25)
for (y in responses) {
  fit <- sep[[sub("goals_", "", y)]]
  plot(m$opponent_rank + ifelse(m$home == 1, 0.2, -0.2), m[[y]], pch = ifelse(m$home == 1, 16, 1),
       col = ifelse(m$home == 1, cols["home"], cols["away"]), xlim = c(0.5, 24.5), ylim = c(0, 8.2),
       xlab = "Opponent's final rank (1 = strongest)", ylab = titles[[y]], main = paste(titles[[y]], "by strength"))
  for (h in 1:0) lines(rank_grid, exp(predict(fit, data.frame(home = h, r5 = (rank_grid - 12) / 5))),
                       col = cols[[2 - h]], lty = 2 - h, lwd = 2)
  legend("topleft", c("Home", "Away"), col = cols, pch = c(16, 1), lty = 1:2, lwd = 2, bty = "n")
}
dev.off()

# Pairs figure: the raw pairs, with the goal difference expected by the joint model
a <- coef(joint)
gd_line <- function(h) {
  e <- a[["home_s"]] * h + a[["r5_s"]] * (rank_grid - 12) / 5
  exp(a[["(Intercept)"]] + a[["side"]] + e) - exp(a[["(Intercept)"]] - e)
}
pairs_file <- file.path(out, "q3_pairs.pdf")
pdf(pairs_file, width = 3.15, height = 1.95, pointsize = 10, compress = FALSE)
par(mar = c(2.5, 2.5, 0.2, 0.2), mgp = c(1.4, 0.35, 0), tcl = -0.25, las = 1)
plot(NA, xlim = c(1, 24), ylim = c(-3, 8.3), xlab = "Opponent's final rank (1 = strongest)", ylab = "Goal difference")
abline(h = 0, col = "grey75")
segments(pairs$rank, pairs$away_gd, pairs$rank, pairs$home_gd, col = "grey60")
lines(rank_grid, gd_line(1), col = cols["home"], lwd = 1.5)
lines(rank_grid, gd_line(0), col = cols["away"], lwd = 1.5, lty = 2)
points(pairs$rank, pairs$away_gd, pch = 21, bg = "white", col = cols["away"], cex = 0.9)
points(pairs$rank, pairs$home_gd, pch = 16, col = cols["home"], cex = ifelse(pairs$difference == 0, 0.45, 0.9))
legend("topleft", c("Home", "Away"), col = cols, pch = c(16, 21), lty = 1:2, lwd = 1.5, bty = "n", cex = 0.95)
dev.off()
# A PDF stores the time it was made. Blank it (same length), so a rerun gives an identical file.
pdf_text <- readLines(pairs_file, encoding = "latin1", warn = FALSE)
writeLines(gsub("(Date \\(D:)[0-9]{14}", "\\120000101000000", pdf_text, useBytes = TRUE), pairs_file, useBytes = TRUE)

# Fit of the joint model: residuals, and observed against expected numbers of matches
png(file.path(out, "diagnostics.png"), width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), las = 1, mgp = c(2.3, 0.7, 0))
side_pch <- ifelse(long$side == 1, 16, 1)
residual_plot <- function(x, xlab, main) {
  plot(x, rstandard(joint), pch = side_pch, xlab = xlab, ylab = "Standardised deviance residual",
       ylim = c(-3, 4), main = main)
  abline(h = c(-2, 0, 2), lty = c(3, 2, 3))
  legend("topleft", c("Scored", "Conceded"), pch = c(16, 1), bty = "n", horiz = TRUE)
}
residual_plot(fitted(joint), "Expected goals", "Residuals by expected goals")
residual_plot(long$opponent_rank, "Opponent's final rank (1 = strongest)", "Residuals by strength")
for (y in responses) {
  tab <- fit_counts[fit_counts$response == y, ]
  mid <- barplot(tab$observed, names.arg = tab$goals, col = "grey80", border = NA, ylim = c(0, 28),
                 xlab = "Goals in the match", ylab = "Matches", main = titles[[y]])
  points(mid, tab$expected, pch = 16)
  legend("topright", c("Observed", "Expected"), pch = c(15, 16), col = c("grey80", "black"),
         pt.cex = c(1.6, 1), bty = "n")
}
dev.off()

# Influence: Cook's distance, and the home ratio when each opponent is left out
png(file.path(out, "influence.png"), width = 2600, height = 1400, res = 200)
par(mfrow = c(2, 3), mar = c(4, 4, 2, 1), las = 1, mgp = c(2.5, 0.7, 0))
plot(m$opponent_rank, cook$scored, pch = ifelse(m$home == 1, 16, 1), xlim = c(1, 24), ylim = c(0, 0.7),
     xlab = "Opponent's final rank (1 = strongest)", ylab = "Cook's distance", main = "Influence on goals scored")
text(rank8, cook$scored[[no8]], "8-0 win", pos = 2)
legend("topleft", c("Home", "Away"), pch = c(16, 1), bty = "n")
# One panel per ratio: the estimate and interval when each opponent is left out in turn
leave_out_panel <- function(k, term, title) {
  one <- influence[influence$model == k, ]
  est <- one[[paste0(term, ".est")]]
  lo  <- one[[paste0(term, ".lo")]]
  hi  <- one[[paste0(term, ".hi")]]
  plot(one$rank_left_out, est, log = "y", pch = 16, xlim = c(1, 24), ylim = range(lo, hi, 1),
       xlab = "Rank of the opponent left out", ylab = "Rate ratio (95% CI)", main = title)
  segments(one$rank_left_out, lo, one$rank_left_out, hi)
  abline(h = 1, lty = 2)
  abline(h = ratios$est[ratios$model == k & ratios$data == "all" & ratios$term == term], col = "grey60")
}
leave_out_panel("scored", "home", "Home ratio, goals scored")
leave_out_panel("conceded", "home", "Home ratio, goals conceded")
leave_out_panel("joint", "home", "Home ratio, joint model")
leave_out_panel("scored", "five_places", "Five places lower, goals scored")
leave_out_panel("joint", "five_places", "Five places lower, joint model")
dev.off()

# ---- 12. Overall conclusions ----------------------------------------------------------
# One table that answers the question. The p-values avoid the approximation that made venue and
# goals conceded look significant (section 7): the exact split test for venue ratios, sign flips
# for goal difference and shuffled ranks for strength. refits_including_none counts how many of the 23
# refits, each leaving out one opponent, have an interval that includes no association. For venue
# ratios the exact interval, which matches the exact test, is shown beside the usual one.
leave_out_count <- function(term) includes_1[[term]][match(names(fits), includes_1$model)]
gd_includes_0 <- sum(sapply(seq_along(d), function(i) prod(t.test(d[-i])$conf.int) < 0))
use <- match(names(fits), own$model)
strength <- ratios[ratios$data == "all" & ratios$term == "five_places", ]
main_results <- rbind(
  data.frame(association = "home v away, same opponent", outcome = names(fits), measure = "rate ratio",
             own[use, c("est", "lo", "hi")], test = "exact split", p = own$exact_p[use],
             refits_including_none = leave_out_count("home"), own[use, c("exact_lo", "exact_hi")]),
  data.frame(association = "home v away, same opponent", outcome = "goal_difference", measure = "goals",
             est = tt$estimate[[1]], lo = tt$conf.int[1], hi = tt$conf.int[2], test = "sign flip",
             p = paired_tab$flip_p[1], refits_including_none = gd_includes_0,
             exact_lo = NA, exact_hi = NA),
  data.frame(association = "opponent five places lower", outcome = strength$model, measure = "rate ratio",
             strength[c("est", "lo", "hi")], test = "shuffled ranks",
             p = strength_tests$shuffle_p[match(strength$model, strength_tests$model)],
             refits_including_none = leave_out_count("five_places"), exact_lo = NA, exact_hi = NA))
rownames(main_results) <- NULL
main_results
save_table(main_results, "main_results.csv")
# Figures are in main_results.csv.
# 1. Venue: with the opponent as its own control, home matches are associated with about twice
#    the goals scored and about half the goals conceded (joint ratio 1.97, 1.31 to 3.03), and
#    a goal difference 1.39 better (0.61 to 2.17).
# 2. Strength: weaker opponents are associated with more goals scored and fewer conceded (joint
#    ratio 1.31 per five places, 1.13 to 1.52). The joint model holds up without the bottom club
#    and when the points won against Ashford are taken out of the rank (section 9). For goals scored
#    alone it does not: it leans on the bottom club, beaten 8-0, and the shuffle test is often above
#    0.05 with the corrected ranks. Goals conceded alone hold up better, though not in every table or
#    by every method. So strength is clear for the two outcomes together, fairly well supported for
#    goals conceded and not established for goals scored alone. Whether it is a straight line is
#    not settled. Venue is not affected.
# 3. Certainty about venue: clear overall and for goals scored, borderline for goals conceded alone.
# 4. For Ashford: judge results against venue and opponent together. The model expects 0.4
#    points (0.1 to 0.9) away to the top club but 2.8 (2.4 to 2.9) at home to the bottom one.
#    Other reasonable models give 0.2 to 0.6 and 2.5 to 2.9 for the same two matches.
#    The away record has room for improvement in both attack and defence, but the data do not show
#    why it is weaker.
# Limitations: one season and 98 goals, so ratios are uncertain. No match dates, so form and
# fixture order cannot be checked. Final rank is only known at the end of the season and may
# not reflect strength on the day. It includes the results against Ashford, and correcting for this
# needs assumptions about the league table, which is not in the data (section 9). Each opponent is
# met once per venue, so venue cannot be separated from anything else that differed between the two
# matches. The joint model was chosen on the same data used to estimate it, but its ratios barely
# change when equal sizes are not assumed (average_ratios.csv).
