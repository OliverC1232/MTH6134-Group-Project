# Maiwand

My Q1 Poisson models for goals are used in the group report (Q1 section and the R code appendix), and I wrote the executive summary. I also fitted Poisson models for Q2 (injuries) and Q3 (playing time) as checks on the logistic and mixed models, write up in q2_q3_poisson.pdf. The Q3 linear model in q1_q3_maiwand.pdf was done before we split the questions by method.

Scripts need league_players.csv (and ashford_matches.csv for poisson_goals.R) in the working directory.

## Files

Used in the group report
- poisson_goals.R - Q1 goals Poisson (Q1 section and appendix), makes fig3_fitted_curves.png
- exec_summary.tex - executive summary

Poisson checks for Q2 and Q3 (agree with the logistic and mixed model results)
- poisson_injury.R - Q2, makes fig_injury_model.png
- poisson_minutes.R - Q3, makes fig_minutes_poisson.png
- write up: q2_q3_poisson.pdf / .tex

Earlier work
- playing_time.R - Q3 linear model, makes fig_minutes_boxplots.png and fig_minutes_diagnostics.png
- write up: q1_q3_maiwand.pdf (Q1 goals and Q3 linear model)

All code last updated 23 Dec.

## Q2 - injury risk

What I did
- Grouped players by age group, training load and previous injuries and fitted a Poisson GLM for number injured with offset log(number of players). Injured is 0/1 so the deviance and residuals are useless unless you group, and the offset means the results are relative risks.
- Used players as the exposure, not minutes, because the log(minutes) coefficient CI (-0.43, 0.81) doesn't include 1.
- Started with all two-way interactions and removed terms with LRTs and AIC.

Final model: log(mu) = log(n) + b0 + b1 A22 + b2 A26 + b3 A30 + b4 Load + b5 Prev

- previous injuries RR 1.47 (1.27, 1.70), age 30+ RR 2.28 (1.23, 4.40), training load RR 1.28 (1.06, 1.54)
- position, BMI and minutes not significant

What I didn't do
- Didn't keep the age x load interaction. It's not significant with age groups (p = 0.12) and with exact ages Poisson gives risks above 1. The load effect is still only there for 26+, same as the logistic models, so that part is better left to them.
- No quasi-Poisson, dispersion is 0.74 so no overdispersion.

Position vs load: log-linear model, independence p = 0.040 but two expected counts under 5, so I merged loads 1 and 2, then p = 0.10. So at most a weak link.

## Q3 - playing time

What I did
- Poisson GLM for minutes with position, age group and training load. It was very overdispersed (phi about 150) so I used quasi-Poisson with F-tests, otherwise even age looks significant.

Final model: log(mu) = b0 + b1 GK + b2 MID + b3 FWD + b4 load

- goalkeepers 1.21 (1.14, 1.28), midfielders 0.88 (0.84, 0.92), forwards 0.77 (0.73, 0.82) times defenders' minutes, load 1.058 per level
- age group not significant (p = 0.37), no position x age interaction (p = 0.85)

What I didn't do
- No AIC, it doesn't exist for quasi-Poisson.
- Didn't use negative binomial as the final model because the variance doesn't grow with the mean, but checked it and it gives the same answer.
- Didn't include club, that's in Chamath's mixed model.
