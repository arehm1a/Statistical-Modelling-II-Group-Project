# Q3 notes on goals scored

How are venue and opponent strength associated with Ashford's goals scored, and how large is the home advantage when we use each opponent as its own control?

## Matching the fixtures

The first thing I wanted to check was how much the 8-0 win affected the comparison. It would be easy to look at the 20 extra home goals and put eight of them down to that match. But Ashford also scored three away against the same side, so the contribution to the difference is actually 8 - 3 = 5.

There is no club name in the match data. Each club has a unique final position, so I used this to pair the games. I checked that each position came up once at home and once away.

![Ashford goals at each venue against the 23 opponents](../outputs/q3/scored_pairs.png)

For the mean difference, every club counts once. This includes the two clubs that Ashford failed to score against in either game. The calculation is (40 - 20) / 23 = 0.87 extra goals at home. Leaving out the bottom side gives (32 - 17) / 22 = 0.68. I kept both games in the main analysis as there was no reason to treat the score as an error.

## Why the matched rate ratio is still 2

Suppose Ashford's mean away to a particular team is m and the mean at home is R times m. Assuming independent Poisson counts, the probability that a goal against this team came at home, given the total, is

$$
p = \frac{Rm}{Rm+m} = \frac{R}{1+R}.
$$

The useful part is that m cancels. If R is the same across teams, we can estimate p by 40/60, giving R = p/(1 - p) = 2. The exact binomial interval for p gives an interval of 1.14 to 3.61 for R after the same conversion. Pairs where Ashford scored no goals give us no information about how the goals were split.

## Choosing the rank model

Rank stays the same within a pair, so matching alone cannot tell us how scoring varies with rank. I fitted a Poisson model to the 46 counts, using away as the reference. I used (rank - 12) / 5 so the rank coefficient gives the log rate ratio for a team five places lower. At rank 12, the fitted means are about 0.78 away and 1.56 at home.

I checked whether the rank trend was different at the two venues. Adding an interaction made little difference (likelihood ratio test, p = 0.548). The quadratic term was less clear-cut (p = 0.063). Its AIC was slightly lower, 131.98 compared with 133.43 for the model with venue and rank alone.

As a second check I fitted the models on 22 clubs and predicted the two games against the remaining club, repeating this for all 23 clubs. The simpler model had a slightly lower total log loss than the quadratic model (69.27 compared with 69.51). There was very little in it, so I kept the simpler model. This assumes that moving from 5th to 10th has the same proportional association with scoring as moving from 15th to 20th.

## Checks and limitations

The model expected about 15 games where Ashford failed to score, compared with 14 observed. Pearson dispersion was 0.99. The 8-0 match had the largest Cook's distance. Leaving out that opponent changed the estimated increase per five places from 31% to 13%.

The usual Poisson test for rank gives a small p-value. I also resampled the 23 pairs with replacement 9,999 times to see how much the estimate varied with the mix of opponents. The bottom club can appear several times or not at all in a sample. The resulting 95% interval for the rate ratio is 0.98 to 1.73, which includes 1. With only one season I would be cautious about putting a precise figure on the rank trend.

For the group write-up, the estimate of 2.00 here refers to goals scored only. The joint model in the group notes also uses goals conceded, so its estimate can differ.

## Files

From the project root, run

```r
source("code/q3/q3_01_goals_scored.R")
```

The [script](../code/q3/q3_01_goals_scored.R) saves the [pairs](../outputs/q3/scored_pairs.csv), [model comparisons](../outputs/q3/scored_models.csv), [coefficients](../outputs/q3/scored_coefficients.csv), [diagnostics](../outputs/q3/scored_diagnostics.csv), [sensitivity checks](../outputs/q3/scored_sensitivity.csv) and [summary](../outputs/q3/scored_summary.csv). The [draft section](../reports/sections/q3_goals_scored.Rmd) reads the results from these files.
