# =============================================================================
# Question 1: which player characteristics are associated with injury risk, and does
# the association between training load and injury depend on age?
# Set the working directory to this folder, then run: source("q1_injury.R", echo = TRUE)
# Every method is from the MTH6134 lecture notes. The week is given beside each step.
# =============================================================================
library(lme4)                                   # glmer(), week 10
out <- "outputs/q1"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)
num <- c()                                      # single numbers quoted in the report

# ---- 1. Data ----------------------------------------------------------------
d <- read.csv("data/league_players.csv")
stopifnot(!anyNA(d))
d$position <- relevel(factor(d$position), ref = "DEF")
d$age_c    <- d$age - 25                        # centred, so main effects apply at age 25, load 3
d$load_c   <- d$training_load - 3
d$mins1000 <- d$minutes_played / 1000
d$gk       <- as.integer(d$position == "GK")
num["n"] <- nrow(d); num["injured"] <- sum(d$injured); num["clubs"] <- length(unique(d$team))

# ---- 2. Exploratory analysis ------------------------------------------------
d$age_group  <- cut(d$age, c(16, 22, 26, 30, 36), labels = c("17-22", "23-26", "27-30", "31-36"))
d$load_group <- cut(d$training_load, c(0, 2, 3, 5), labels = c("1-2", "3", "4-5"))
prev <- aggregate(injured ~ prev_injuries, d, mean); prev$n <- as.vector(table(d$prev_injuries))
prev; save_csv(prev, "eda_previous_injuries.csv")
pos <- 100 * tapply(d$injured, d$position, mean); pos
num["gk_rate"] <- pos["GK"]
num["outfield_rate"] <- 100 * mean(d$injured[d$gk == 0])
aggregate(cbind(bmi, minutes_played) ~ injured, d, mean)
# -> Injury rises with previous injuries. Body mass index and minutes barely differ.

# ---- 3. Model selection by likelihood ratio tests (week 3, interactions week 4) -
# Binary response, so logistic regression. Start with every characteristic and the interaction
# in the question. Drop the term with the largest p-value until all are below 0.05. Age and
# load stay while their interaction is in the model (principle of hierarchy, week 4).
step1 <- glm(injured ~ age_c * load_c + prev_injuries + position + bmi + mins1000,
             family = binomial, data = d)
test1 <- drop1(step1, test = "Chisq"); test1    # minutes played: largest p (0.95), drop
step2 <- update(step1, . ~ . - mins1000)
test2 <- drop1(step2, test = "Chisq"); test2    # body mass index: largest p (0.85), drop
step3 <- update(step2, . ~ . - bmi)
test3 <- drop1(step3, test = "Chisq"); test3    # position: largest p (0.47), drop
final <- update(step3, . ~ . - position)
test4 <- drop1(final, test = "Chisq"); test4    # both remaining terms have p < 0.001, keep
# Table of the steps: one row from each test
get_row <- function(test, term, decision)
  data.frame(term, LRT = test[term, "LRT"], df = test[term, "Df"], p = test[term, "Pr(>Chi)"], decision)
steps <- rbind(get_row(test1, "mins1000", "dropped"), get_row(test2, "bmi", "dropped"),
               get_row(test3, "position", "dropped"), get_row(test4, "prev_injuries", "kept"),
               get_row(test4, "age_c:load_c", "kept"))
steps; save_csv(steps, "selection.csv")
final <- glm(injured ~ age_c * load_c + prev_injuries, family = binomial, data = d)  # the same model
summary(final); num["aic"] <- AIC(final)
# Load as five categories instead of a straight line?
as_cat <- anova(final, glm(injured ~ age_c * factor(training_load) + prev_injuries,
                           family = binomial, data = d), test = "Chisq")
as_cat; num["load_cat_p"] <- as_cat[2, "Pr(>Chi)"]
# Curves for age or load?
curve_age  <- anova(final, update(final, . ~ . + I(age_c^2)), test = "Chisq");  curve_age
curve_load <- anova(final, update(final, . ~ . + I(load_c^2)), test = "Chisq"); curve_load
num["curve_age_p"] <- curve_age[2, "Pr(>Chi)"]; num["curve_load_p"] <- curve_load[2, "Pr(>Chi)"]
# -> A straight line on the log odds scale is enough for both.

# ---- 4. Odds ratios with 95% confidence intervals (week 3) ------------------
# With an interaction, the log odds ratio for load at a given age is b_load + b_int * (age - 25).
# Its variance uses Var(X + Y) = Var(X) + Var(Y) + 2Cov(X, Y), as in week 9.
combine <- function(w, fit = final) {           # w = weight on each coefficient
  est <- sum(w * coef(fit)); se <- sqrt(drop(w %*% vcov(fit) %*% w))
  est + c(0, -1.96, 1.96) * se
}
or_row <- function(label, w) setNames(data.frame(label, t(exp(combine(w)))), c("effect", "OR", "lo", "hi"))
# order: intercept, age, load, previous injuries, age x load
ors <- rbind(or_row("load_20", c(0, 0, 1, 0, -5)), or_row("load_25", c(0, 0, 1, 0, 0)),
             or_row("load_30", c(0, 0, 1, 0, 5)),  or_row("load_34", c(0, 0, 1, 0, 9)),
             or_row("previous", c(0, 0, 0, 1, 0)),
             or_row("age5_load2", c(0, 5, 0, 0, -5)), or_row("age5_load4", c(0, 5, 0, 0, 5)))
ors; save_csv(ors, "odds_ratios.csv")
# Estimated risks for players with no previous injuries
risk <- expand.grid(age = c(20, 30), load = c(2, 4))
risk <- cbind(risk, 100 * plogis(t(mapply(function(a, l)
  combine(c(1, a - 25, l - 3, 0, (a - 25) * (l - 3))), risk$age, risk$load))))
names(risk)[3:5] <- c("est", "lo", "hi"); risk; save_csv(risk, "risks.csv")

# ---- 5. Model fit (week 4) --------------------------------------------------
# The residual deviance says nothing about fit for 0/1 data (week 4), so compare observed and
# fitted injuries in groups of players with similar characteristics.
d$fit <- fitted(final)
grouped <- function(f) {
  g <- aggregate(f, d, sum); names(g)[ncol(g) - 2:0] <- c("observed", "expected", "variance")
  g$pearson <- (g$observed - g$expected) / sqrt(g$variance); g
}
d$v <- d$fit * (1 - d$fit); d$one <- 1
g1 <- grouped(cbind(injured, fit, v) ~ age_group + load_group)
g1$n <- aggregate(one ~ age_group + load_group, d, sum)$one
g1; save_csv(g1, "fit_age_load.csv")
g2 <- grouped(cbind(injured, fit, v) ~ prev_injuries); g2
num["max_pearson"] <- max(abs(c(g1$pearson, g2$pearson)))
# The groups above can hide misfit, so also look at players with the lowest estimated risk
tenth <- cut(d$fit, quantile(d$fit, 0:10 / 10), include.lowest = TRUE, labels = 1:10)
g3 <- data.frame(tenth = 1:10, n = as.vector(table(tenth)), observed = tapply(d$injured, tenth, sum),
                 expected = tapply(d$fit, tenth, sum))
g3; save_csv(g3, "fit_by_risk.csv")
num[c("low_n", "low_obs", "low_exp")] <- unlist(g3[1, 2:4])
num[c("next_n", "next_obs", "next_exp")] <- unlist(g3[2, 2:4])
# -> Good agreement by age, load and previous injuries, but the lowest-risk tenth had more
#    injuries than expected and the next tenth fewer, so a single low estimated risk is unreliable.

# Influence: Cook's distance above 8 / (n - 2p) (weeks 1 and 4)
cook <- cooks.distance(final); p <- length(coef(final))
flagged <- cook > 8 / (nrow(d) - 2 * p)
num["flagged"] <- sum(flagged); num["max_cook"] <- max(cook)
t <- drop1(update(final, data = d[!flagged, ]), test = "Chisq"); t
num["int_p_noflag"] <- t["age_c:load_c", "Pr(>Chi)"]

# ---- 6. Clubs: players are grouped, so try a random intercept (week 10) -----
club <- glmer(injured ~ age_c * load_c + prev_injuries + (1 | team), family = binomial, data = d)
summary(club); num["club_var"] <- as.numeric(VarCorr(club)$team); num["aic_club"] <- AIC(club)
# -> Estimated variance 0: nothing to gain from a hierarchical model.

# ---- 7. Checks on the main result -------------------------------------------
# (a) A separate age association for goalkeepers
gk <- glm(injured ~ age_c * load_c + prev_injuries + gk * age_c, family = binomial, data = d)
t <- anova(final, gk, test = "Chisq"); t
num["gk_LRT"] <- t[2, "Deviance"]; num["gk_p"] <- t[2, "Pr(>Chi)"]; num["aic_gk"] <- AIC(gk)
num["int_p_gk"] <- drop1(gk, test = "Chisq")["age_c:load_c", "Pr(>Chi)"]
num["old_gk"] <- sum(d$gk == 1 & d$age > 27)
# (b) Without the few players on loads 1 and 5
mid <- update(final, data = subset(d, training_load %in% 2:4))
num["int_p_mid"] <- drop1(mid, test = "Chisq")["age_c:load_c", "Pr(>Chi)"]
num["n_extreme"] <- sum(!d$training_load %in% 2:4)
num[c("mid30", "mid30_lo", "mid30_hi")] <- exp(combine(c(0, 0, 1, 0, 5), mid))

# ---- 8. Ashford -------------------------------------------------------------
ash <- d[d$team == "Ashford United", ]
num["ash_n"] <- nrow(ash)
# From what age is the interval for load above 1? Look at each whole year of age.
by_age <- t(sapply(17:36, function(a) c(age = a, exp(combine(c(0, 0, 1, 0, a - 25))))))
by_age; clear_age <- min(by_age[by_age[, 3] > 1, "age"]); num["clear_age"] <- clear_age
num[c("clear_or", "clear_lo", "clear_hi")] <- by_age[by_age[, "age"] == clear_age, 2:4]
num["ash_watch"] <- sum(ash$age >= clear_age & ash$training_load >= 4)
ash[order(-ash$fit), c("position", "age", "training_load", "prev_injuries", "fit")][1:6, ]
num

# ---- 9. Figure: estimated risk by age ---------------------------------------
pdf(file.path(out, "risk_by_age.pdf"), width = 2.75, height = 2.35, pointsize = 9)
par(mar = c(3, 3, 0.4, 0.4), mgp = c(1.8, 0.5, 0), tcl = -0.25, las = 1)
ages <- 17:36; cols <- c("2" = "#2166AC", "4" = "#B2182B")
plot(NA, xlim = c(17, 36), ylim = c(0, 65), xlab = "Age (years)", ylab = "Estimated risk of injury (%)")
for (l in c(2, 4)) {
  r <- 100 * plogis(sapply(ages, function(a) combine(c(1, a - 25, l - 3, 0, (a - 25) * (l - 3)))))
  col <- cols[as.character(l)]
  polygon(c(ages, rev(ages)), c(r[2, ], rev(r[3, ])), col = adjustcolor(col, 0.18), border = NA)
  lines(ages, r[1, ], col = col, lwd = 2, lty = if (l == 2) 2 else 1)
}
legend("topleft", c("Load 4", "Load 2"), col = cols[c("4", "2")], lwd = 2, lty = 1:2, bty = "n")
dev.off()
save_csv(data.frame(name = names(num), value = unname(num)), "numbers.csv")
