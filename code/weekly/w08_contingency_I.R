# =============================================================================
# w08_contingency_I.R - Data Brief week 8: relationships between categorical variables
# (two-way tables; chi-squared tests; log-linear models; logistic <-> log-linear link).
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players; m <- matches
p$load3 <- cut(p$training_load, c(0, 2, 3, 5), labels = c("Low(1-2)", "Mid(3)", "High(4-5)"))

# ---- 1. Two-way tables, with proportions (not just counts) ---------------------------
tab_pi <- table(position = p$position, injured = p$injured)
tab_pi; round(prop.table(tab_pi, 1), 3)
chisq.test(tab_pi)

tab_pl <- table(position = p$position, load = p$training_load)
tab_pl; round(prop.table(tab_pl, 1), 2)
chisq.test(tab_pl)                 # small expected counts at load 1 -> check with simulation
chisq.test(tab_pl, simulate.p.value = TRUE, B = 5000)

tab_li <- table(load = p$load3, injured = p$injured)
round(prop.table(tab_li, 1), 3); chisq.test(tab_li)

tab_hr <- table(venue = m$home_away, result = m$result)
tab_hr; fisher.test(tab_hr)        # 46 matches: exact test

# ---- 2. Same questions as Poisson log-linear models -------------------------------------
d_pl <- as.data.frame(tab_pl)
ll_ind <- glm(Freq ~ position + load, family = poisson, data = d_pl)       # independence
c(G2 = deviance(ll_ind), df = df.residual(ll_ind),
  p_value = pchisq(deviance(ll_ind), df.residual(ll_ind), lower.tail = FALSE))
# Ordinal association (load ordered): row-effects model, one slope per position
d_pl$score <- as.numeric(as.character(d_pl$load))
ll_row <- glm(Freq ~ position + load + position:score, family = poisson, data = d_pl)
anova(ll_ind, ll_row, test = "Chisq")

# ---- 3. Logistic and log-linear give the same association ----------------------------------
d_li <- as.data.frame(table(load = p$load3, injured = p$injured))
ll_li <- glm(Freq ~ load * injured, family = poisson, data = d_li)
lg_li <- glm(injured ~ load3, family = binomial, data = p)
rbind(loglinear = coef(ll_li)[grep(":", names(coef(ll_li)))], logistic = coef(lg_li)[-1])
