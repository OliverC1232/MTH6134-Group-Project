# Decision Notes

This document records the analytical decisions made during the Statistical Modelling II group project.

## 6th November 2026 – Player Injury Analysis

- **Dataset:** league_players.csv (620 players across 24 clubs).
- **Research focus:** Investigating factors associated with player injuries.
- **Model considered:** Logistic regression.
- **Outcome variable:** injured (0 = not injured, 1 = injured).
- **Explanatory variables:** Previous injuries, age, training load and playing position.
- **Reason for model choice:** Logistic regression is appropriate because the outcome variable is binary.
- **Additional analysis:** Compared injury rates across clubs.
- **Current findings:** Injury rates ranged from 8.33% to 44.44% across clubs.

## 20th November 2026 - Contingency Table
- **Dataset:** league_players.csv (620 players across 24 clubs).
- **Research focus:** Investigating associations between injury history, current injuries and playing position
- **Model considered:** Contingency Table
- **Key Findings:** Previous injury history was significantly associated with current injuries, while playing position was not significantly associated with injuries overall.
- **Model Comparison:** Simple log-linear model was considered
- **Final Model:** frequency ~ history * injured + position, with no significant evidence of poor fit (p=0.1663)
- **Next Steps:** Share findings and start prep for write up

## 8th December 2026 - Playing Time Analysis
- **Dataset:** league_players.csv (620 players across 24 clubs).
- **Research focus:** Investigating how player age, position and training load relate to the total minutes played
- **Model considered:** Multiple linear regression
- **Outcome variable:** minutes_played
- **Explanatory variables:** Age, playing position and training load
- **Reason for model choice:** Multiple linear regression was selected because minutes played is a continuous variable
- **Model comparison:** Tested age-by-position interaction, it didn't significantly improve the model (p=0.8716)
- **Final model:** minutes_played ~ age + position + training_load, training load significantly improved model fit (p<0.001)
- **Sensitivity analysis:** Excluding observation 43 and the 16 players recording 3960 minutes didn't materially change the main conclusions
- **Next steps:** Prepare findings and statistical interpretation for the group report

## 9th December 2026 - Playing Time Analysis
- **Report preparation:** Drafted the Q3 section for the group report, explaining the modelling approach, model selection, findings and diagnostics
- **Key Findings:** Training load was positively associated with playing time (coefficient = 143.92, 95% CI: 96.13-191.70), while age wasn't statistically significant (p = 0.806)
- **Model fit:** Final model explained 28.01% of the variation in minutes played (adjusted R^2 = 0.2743)
- **Model diagnostics:** Breusch-Pagan test showed no significant evidence of heteroscedasticity (p = 0.222)
- **Visualisation:** Selected a regression prediction plot showing predicted minutes played against training load, with separate lines for each playing position and 95% confidence intervals
- **Next steps:** Generate the final figure, add it to the report and review the PDF

These notes will be updated as the group discusses and finalises its analytical decisions.
