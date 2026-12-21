# =============================================================================
# w09_contingency_II.R - Data Brief week 9: three-way tables, conditional independence
# and graphical models (Weeks 8-9 practical style: drop1 one term at a time).
# =============================================================================
source("code/00_setup.R")
out <- "outputs/weekly"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
p <- players
p$GK    <- factor(ifelse(p$position == "GK", "GK", "Outfield"), levels = c("Outfield", "GK"))
p$load3 <- cut(p$training_load, c(0, 2, 3, 5), labels = c("Low(1-2)", "Mid(3)", "High(4-5)"))
p$inj   <- factor(p$injured, labels = c("No", "Yes"))
p$age2  <- cut(p$age, c(16, 26, 37), labels = c("17-26", "27-36"))

# ---- 1. Goalkeeper x load x injured -----------------------------------------------------
t3 <- table(P = p$GK, L = p$load3, I = p$inj); ftable(t3)
d3 <- as.data.frame(t3)
sat  <- glm(Freq ~ P * L * I, family = poisson, data = d3)
drop1(sat, test = "Chisq")                                # three-way interaction?
no3  <- update(sat, . ~ . - P:L:I); drop1(no3, test = "Chisq")
ci   <- update(no3, . ~ . - P:I)                          # P independent of I given L
c(G2 = deviance(ci), df = df.residual(ci),
  p_value = pchisq(deviance(ci), df.residual(ci), lower.tail = FALSE))
# Graphical model for [PL][LI]:  P - L - I  (position and injury linked only through load)
mantelhaen.test(t3)                                        # load-adjusted GK odds ratio
fisher.test(table(p$GK, p$inj))$estimate                  # crude GK odds ratio

# ---- 2. Age band x load x injured: is the load-injury association the same at all ages? --
t4 <- table(A = p$age2, L = p$load3, I = p$inj); ftable(t4)
d4 <- as.data.frame(t4)
sat4 <- glm(Freq ~ A * L * I, family = poisson, data = d4)
drop1(sat4, test = "Chisq")
# A significant A:L:I term means the L-I association differs between age groups:
# the contingency-table version of the age x load interaction found in Q1.
round(prop.table(t4, c(1, 2))[, , "Yes"], 2)               # injury rate by age band and load
