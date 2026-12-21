# =============================================================================
# w10_specialised.R - Data Brief week 10: outcomes needing more than the standard models
# (Week 10 practical: proportional odds + PO check; matched pairs; home advantage).
# =============================================================================
source("code/00_setup.R")
library(ordinal)
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players; m <- matches
p$tl <- factor(p$training_load, ordered = TRUE); p$mins1000 <- p$minutes_played / 1000

# ---- 1. Training load (ordinal 1-5): proportional odds model --------------------------
po_full <- polr(tl ~ position + mins1000 + age + bmi + prev_injuries, data = p, Hess = TRUE)
po_red  <- polr(tl ~ position + mins1000, data = p, Hess = TRUE)
anova(po_red, po_full)
po_int  <- polr(tl ~ position * mins1000, data = p, Hess = TRUE)
anova(po_red, po_int)
round(exp(cbind(OR = coef(po_red), confint(po_red))), 3)   # ORs for a HIGHER load category

# PO assumption check (Week 10 practical): separate logits for each cumulative split
splits <- sapply(2:5, function(k) coef(glm(I(training_load >= k) ~ position + mins1000,
                                           family = binomial, data = p))[-1])
colnames(splits) <- paste0("load>=", 2:5); round(splits, 2)
nominal_test(clm(tl ~ position + mins1000, data = p))      # formal LRT version

# Fitted category probabilities by position at average minutes
nd <- data.frame(position = levels(p$position), mins1000 = mean(p$mins1000))
cbind(nd, round(predict(po_red, nd, type = "probs"), 2))

# ---- 2. Match result (L < D < W): proportional odds ------------------------------------
po_res <- polr(result ~ home_away + opponent_rank, data = m, Hess = TRUE)
round(exp(cbind(OR = coef(po_res), confint(po_res))), 3)
sapply(c("D", "W"), function(k) coef(glm(I(result >= k) ~ home_away + opponent_rank,
                                        family = binomial, data = m))[-1])

# ---- 3. Matched pairs: each opponent played once at home and once away -----------------
h <- m[m$home_away == "Home", ]; a <- m[m$home_away == "Away", ]
h <- h[order(h$opponent_rank), ]; a <- a[order(a$opponent_rank), ]
stopifnot(all(h$opponent_rank == a$opponent_rank))
tab_win <- table(Home_win = h$result == "W", Away_win = a$result == "W"); tab_win
mcnemar.test(tab_win)                                     # discordant pairs only
# Conditional analysis of goals: given total goals vs an opponent, the home share is
# binomial with p = RR/(1+RR) (equivalent to Poisson with opponent fixed effects)
cond <- function(yh, ya) { k <- (yh + ya) > 0
  f <- glm(cbind(yh[k], ya[k]) ~ 1, family = binomial)
  round(exp(c(RR = coef(f), confint.default(f))), 3) }
cond(h$goals_scored, a$goals_scored)                      # home/away ratio, goals for
cond(a$goals_conceded, h$goals_conceded)                  # away/home ratio, goals against
