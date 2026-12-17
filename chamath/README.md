# Mixed models - MTH6134 group project

Mixed model versions of our three questions (goals, injuries, minutes played), fitted in R with lme4.

## Files

- `mixed_models.R` - all the code. Put it in the same folder as the data files and run it. It saves the three figures below as PNG files.
- `mixed_models_summary.tex` / `.pdf` - 2 page write-up of the results
- `fig_opponent_effects` - Q-Q plot of the opponent effects in the goals scored model
- `fig_club_effects` - Q-Q plot of the club effects in the minutes played model
- `fig_minutes_age` - minutes played vs age by position

Needs `lme4` (`install.packages("lme4")`).

## Figures

**Opponent effects (goals scored)**

![opponent effects](fig_opponent_effects.png)

Q-Q plot of the estimated opponent effects from the goals scored model. The points are close to the line apart from the one at the top right, which is the bottom club (the 8-0 win).

**Club effects (minutes played)**

![club effects](fig_club_effects.png)

Q-Q plot of the estimated club effects from the minutes played model. The points are close to the line, so the normal assumption for the club effects looks fine. The effects range from about -120 to +100 minutes, so clubs only explain about 2% of the variation.

**Minutes played vs age**

![minutes vs age](fig_minutes_age.png)

Each point is a player, coloured by position. The lines are fitted values for an average club at training load 3. The lines are flat because age has no effect, and the gaps between them are the position effects (keepers play the most, forwards the least).
