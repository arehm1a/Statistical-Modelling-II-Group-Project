# Ian - Q1 week-by-week analysis

**Q1:** Which player characteristics are associated with injury risk, and does the association between training load and injury depend on age?

**Owner:** Ian (B). These scripts work through Q1 using each week's lecture method, following the Data Brief's suggested weekly activities. They build on the shared spec `code/q1/q1_00_model_spec.R`, so they use the same data and final model as `q1_01`–`q1_05`.

**How this relates to `code/weekly/`:** Mahin's `code/weekly/` applies each lab week's method across the whole project (all three questions). This folder goes deeper on Q1 only, and adds checks not done there: IWLS by hand (week 2), the exposure/offset test for minutes played (week 5), the crossover age with a delta-method CI, the under-23 vs 23+ load check, Hosmer–Lemeshow across several group numbers, and observed vs expected injuries by club.

## How to run
From the project root: `source("code/ian_q1/w04_week4_interactions_and_fit.R")` (any script runs on its own). Figures and tables are saved to `outputs/ian_q1/`. Week 10 needs `lme4`, which `code/00_setup.R` installs.

| Script | Lecture week (Data Brief lab week) | What it does |
|---|---|---|
| `w00_setup.R` | — | Sources the shared spec; refits the final model on the original age/load scale (checked identical to the spec's centred `f_final`); helpers |
| `w01_week1_eda_and_linear_model.R` | 1 (lab 2) | Variable types, injury rates, age x load table, plots; linear probability model and why it fails |
| `w02_week2_glm_setup.R` | 2 (lab 3) | GLM components; logit vs probit vs cloglog; IWLS coded by hand, matching `glm()` |
| `w03_week3_logistic_regression.R` | 3 (lab 4) | Full model, Wald vs LRT, `drop1`, backward AIC, functional form, odds ratios (Wald and profile CIs) |
| `w04_week4_interactions_and_fit.R` | 4 (lab 5) | Interaction tests, final model, Hosmer–Lemeshow across group numbers, binned residuals, influence, ORs by age, crossover age (delta method), predicted-risk figure |
| `w05_week5_exposure.R` | 5 (lab 6) | Exposure: cloglog with log(minutes) as an offset vs a free coefficient |
| `w06_weeks6and8_contingency_tables.R` | 6 & 8 (labs 8–9) | Chi-square/Fisher tests; three-way log-linear model (age group x load x injury); partial vs marginal ORs |
| `w10_week10_clustering_by_club.R` | 10 (lab 11) | Club random intercept and slope (`glmer`); observed vs expected injuries by club |

Week 9 (proportional odds, matched pairs) does not apply to a binary player-level outcome; Q2 and Q3 use it.

## Cautions for the write-up
- **Hosmer–Lemeshow** depends on the number of groups (significant with 10, not with 8, 12 or 15). The largest gap is in the lowest-risk decile (9 injuries, 3.5 expected). No single group of players clearly explains it: young players on high load are 27 of its 63 players and goalkeepers are 6. Report the misfit as sensitive to the grouping.
- **Extremes of the interaction:** the clear positive load association starts at age 26 (the CI includes 1 from age 19 to 25). The model's odds ratios are below 1 for the youngest players, and so is the separate under-23 estimate (0.77, CI 0.46 to 1.28). Report the association in young players as "uncertain", not "protective".
- **Clubs:** the club variance is 0 (singular fit), so clustering does not change the Q1 conclusions.
