# Maiwand – Poisson GLMs (Q2 and Q3)

My main part of the project is the **Poisson** analysis for **Q2** (injury risk and the position–load link) and **Q3** (playing time by position and age group). The full write-up is `q2_q3_poisson.pdf`, set out in the template from the main README (model type, model selection, goodness of fit, results, key message).

Run the R scripts with `league_players.csv` in the working directory.

## Files

| File | What it is |
|---|---|
| `q2_q3_poisson.pdf` / `.tex` | Write-up for Q2 and Q3 (Poisson) |
| `poisson_injury.R` | Q2 code: injury rate model and log-linear models for position × load |
| `poisson_minutes.R` | Q3 code: Poisson / quasi-Poisson model for minutes played |
| `fig_injury_model.png` | Q2 Figure 1: predicted injury risk, and training load by position |
| `fig_injury_diagnostics.png` | Q2 residuals, Q-Q plot and Cook's distance |
| `fig_minutes_poisson.png` | Q3 Figure 2: fitted minutes by position and load, and the variance check |
| `fig_minutes_poisson_diagnostics.png` | Q3 residuals (ordinary Poisson against quasi-Poisson), Q-Q plot and Cook's distance |

Earlier work, kept for comparison:

| File | What it is |
|---|---|
| `q1_q3_maiwand.pdf` / `.tex` | Q1 goals (Poisson GLMs) and Q3 minutes (normal linear model) |
| `poisson_goals.R`, `fig3_fitted_curves.png` | Q1 code and figure |
| `playing_time.R`, `fig_minutes_boxplots.png`, `fig_minutes_diagnostics.png` | Q3 linear model code and figures |

## Q2 – Injury risk and training load

**Part A: injury.** Players grouped by age group, training load and previous injuries; Poisson GLM for the number injured with offset log(number of players), so exp(β) is a relative risk.

log μ = log n + β0 + β1 A22 + β2 A26 + β3 A30 + β4 Load + β5 Prev

- Previous injuries: RR 1.47 (1.27, 1.70) per injury
- Training load: RR 1.28 (1.06, 1.54) per level
- Age 30+: RR 2.28 (1.23, 4.40) against 17–21
- Load effect within age groups: 1.03 (17–21), 0.95 (22–25), 1.57 (26–29), 1.52 (30+), the same pattern as the logistic models' age × load interaction (the Poisson model can't fit that interaction reliably, because it predicts risks above 1)
- Position, BMI and minutes not needed (p > 0.5)
- Deviance 59.1 on 72 df, dispersion 0.74; a binomial GLM keeps the same terms

**Part B: position × load.** Log-linear (Poisson) model for the 4 × 5 table. Independence: p = 0.040, but two expected counts are below 5; with loads 1–2 merged, p = 0.10. Injury is independent of position given load (p = 0.75).

**Key message:** injury history, age 30+ and, for players aged 26 and over, high training load go with higher injury risk. Position is not linked to injury, directly or through training load.

## Q3 – Playing time

Ordinary Poisson is badly overdispersed (deviance 95,966 on 612 df, φ ≈ 150), so we use quasi-Poisson with F-tests.

log μ = β0 + β1 GK + β2 MID + β3 FWD + β4 load,  Var(Y) = φμ

- Goalkeepers 1.21 (1.14, 1.28), midfielders 0.88 (0.84, 0.92), forwards 0.77 (0.73, 0.82) times defenders' minutes
- Training load: 1.058 (1.038, 1.078) per level
- Age group not needed (F = 1.06, p = 0.37), and no position × age interaction (p = 0.85)
- Same conclusions from a negative binomial GLM and from the linear model

**Key message:** playing time depends on position and training load, not on age.
