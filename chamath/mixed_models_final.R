## MTH6134 group project - mixed models
## Q1 goals (Ashford's matches) and Q3 minutes played (all players)
## needs lme4: install.packages("lme4") if you haven't got it

library(lme4)


#### data ####

# change .php to .csv if your copies are csv files
players <- read.csv("league_players.php", stringsAsFactors = TRUE)
matches <- read.csv("ashford_matches.php", stringsAsFactors = TRUE)

# quick look at the variables we use
nrow(matches)                   # 46 matches
table(matches$goals_scored)     # mostly 0 to 2
table(matches$goals_conceded)
range(players$minutes_played)   # 105 to 3960
range(players$age)              # 17 to 36

# there's no opponent name column but each rank appears twice (home + away)
# so we can use the rank to identify the opponent
matches$opponent <- factor(matches$opponent_rank)

# centre age at 25 so the intercept is for a 25 year old
players$age_c <- players$age - 25

# LRT for the random effect: mixed model vs the same model without it (1 extra parameter)
re_test <- function(mixed, plain) {
  lrt <- as.numeric(2 * (logLik(mixed) - logLik(plain)))
  round(c(LRT = lrt, p = 1 - pchisq(lrt, 1), AIC_mixed = AIC(mixed), AIC_without = AIC(plain)), 3)
}

# "boundary (singular) fit" messages = random effect SD estimated as 0,
# so the model is basically the same as the normal glm


#### Q1 goals ####

# goals scored, poisson with random intercept for opponent
q1s <- glmer(goals_scored ~ home_away + opponent_rank + (1 | opponent),
             family = poisson, data = matches)

# save the opponent effects now for the figure - later refits change what's stored in q1s
q1s_effects <- ranef(q1s)$opponent[, "(Intercept)"]
sum(residuals(q1s, type = "pearson")^2) / df.residual(q1s)  # dispersion, should be around 1
sum(abs(residuals(q1s, type = "pearson")) > 2)              # large pearson residuals (none)

summary(q1s)                                                # opponent SD is under random effects
exp(fixef(q1s))                                             # rate ratios
exp(confint(q1s, parm = "beta_", method = "Wald"))

# interaction? (no, p = 0.56)
anova(q1s, update(q1s, . ~ . + home_away:opponent_rank))
# both main effects needed - ignore the convergence warning, it's for one of the reduced models
drop1(q1s, test = "Chisq")
re_test(q1s, glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = matches))

# goals conceded, same thing
q1c <- glmer(goals_conceded ~ home_away + opponent_rank + (1 | opponent),
             family = poisson, data = matches)
sum(residuals(q1c, type = "pearson")^2) / df.residual(q1c)
sum(abs(residuals(q1c, type = "pearson")) > 2)
summary(q1c)
exp(fixef(q1c))
exp(confint(q1c, parm = "beta_", method = "Wald"))
anova(q1c, update(q1c, . ~ . + home_away:opponent_rank))
drop1(q1c, test = "Chisq")
re_test(q1c, glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches))

# expected goals against a typical team of a given rank (no opponent effect)
bs <- fixef(q1s)
bc <- fixef(q1c)
exp(bs[["(Intercept)"]] + bs[["opponent_rank"]] * 2)                            # scored, away at 2nd
exp(bs[["(Intercept)"]] + bs[["home_awayHome"]] + bs[["opponent_rank"]] * 22)   # scored, home to 22nd
exp(bc[["(Intercept)"]] + bc[["opponent_rank"]] * 2)                            # conceded, away at 2nd
exp(bc[["(Intercept)"]] + bc[["home_awayHome"]] + bc[["opponent_rank"]] * 22)   # conceded, home to 22nd

# refit without the 8-0 game to see how much it matters
q1s_no8 <- update(q1s, data = subset(matches, goals_scored < 8))
summary(q1s_no8)
exp(confint(q1s_no8, parm = "beta_", method = "Wald"))


#### Q3 minutes played ####

# lmm with random intercept for club
# fitted with ML (REML = FALSE) so we can compare models with anova
q3 <- lmer(minutes_played ~ age_c + position + training_load + (1 | team),
           data = players, REML = FALSE)
drop1(q3, test = "Chisq")  # age isn't significant but we keep it since the question is about age
anova(q3, update(q3, . ~ . + I(age_c^2)))
anova(q3, update(q3, . ~ . + age_c:position))
anova(q3, update(q3, . ~ . + prev_injuries + bmi + injured))
q3_lm <- lm(minutes_played ~ age_c + position + training_load, data = players)
re_test(q3, q3_lm)
coef(q3_lm)  # ordinary linear model gives almost the same estimates

# refit with REML for the final estimates
q3 <- update(q3, REML = TRUE)
summary(q3)
confint(q3, parm = "beta_", method = "Wald")
vc <- as.data.frame(VarCorr(q3))
vc$vcov[1] / sum(vc$vcov)  # proportion of variance from clubs

# typical minutes by position for a 25 year old on load 3 (average club)
b3 <- fixef(q3)
b3[["(Intercept)"]] + 3 * b3[["training_load"]] +
  c(DEF = 0, FWD = b3[["positionFWD"]], GK = b3[["positionGK"]], MID = b3[["positionMID"]])
ranef(q3)$team["Ashford United", ]  # ashford's club effect in minutes

# checks
plot(fitted(q3), residuals(q3), xlab = "Fitted minutes", ylab = "Residual")
abline(h = 0)
qqnorm(residuals(q3))
qqline(residuals(q3))
# (the QQ-plot of the club effects is in the figures section)
tapply(residuals(q3), players$position, sd)  # similar spread for each position

# players at the 3960 minute cap
capped <- players$minutes_played == 3960
sum(capped)                       # 16 players
table(players$position[capped])   # 12 of them goalkeepers
summary(residuals(q3)[capped])    # all positive
max(fitted(q3))                   # fitted values only reach about 3600


#### figures (saved as png files in the working directory) ####

# QQ-plots of the random effects (BLUPs), like the week 10 notes
png("fig_opponent_effects.png", width = 4.5, height = 4.5, units = "in", res = 200)
qqnorm(q1s_effects, main = "QQ-plot: opponent effects (goals scored)")
qqline(q1s_effects)
dev.off()

club_effects <- ranef(q3)$team[, "(Intercept)"]
png("fig_club_effects.png", width = 4.5, height = 4.5, units = "in", res = 200)
qqnorm(club_effects, main = "QQ-plot: club effects (minutes)")
qqline(club_effects)
dev.off()

# minutes vs age with fitted lines for each position (at load 3)
set.seed(1)  # so the jitter is the same every run
png("fig_minutes_age.png", width = 6, height = 4, units = "in", res = 200)
par(mar = c(4.5, 4.5, 1, 1))
cols <- c("darkorange", "purple", "steelblue", "forestgreen")  # DEF, FWD, GK, MID
plot(minutes_played ~ jitter(age), data = players, col = cols[position], pch = 19, cex = 0.5,
     ylim = c(0, 4500), xlab = "Age", ylab = "Minutes played")
# marginal fitted values (fixed effects only, no club effect) - week 10 notes
pos_effect <- c(0, b3[["positionFWD"]], b3[["positionGK"]], b3[["positionMID"]])  # DEF is the baseline
for (i in 1:4) {
  lines(17:36, b3[["(Intercept)"]] + pos_effect[i] + b3[["age_c"]] * (17:36 - 25) + b3[["training_load"]] * 3,
        col = cols[i], lwd = 2)
}
legend("top", legend = levels(players$position), col = cols, pch = 19, lwd = 2,
       horiz = TRUE, bty = "n", cex = 0.8)
dev.off()
