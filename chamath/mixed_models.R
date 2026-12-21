## MTH6134 group project - mixed models
## Q1 goals, Q2 injuries, Q3 minutes played
## needs lme4: install.packages("lme4") if you haven't got it

library(lme4)


#### data ####

# change .php to .csv if your copies are csv files
players <- read.csv("league_players.php", stringsAsFactors = TRUE)
matches <- read.csv("ashford_matches.php", stringsAsFactors = TRUE)

# there's no opponent name column but each rank appears twice (home + away)
# so we can use the rank to identify the opponent
matches$opponent <- factor(matches$opponent_rank)

# centre age at 25 and load at 3 so the coefficients are easier to interpret
players$age_c <- players$age - 25
players$load_c <- players$training_load - 3

# LRT for the random effect: mixed model vs the same glm without it (1 extra parameter)
re_test <- function(mixed, plain) {
  lrt <- as.numeric(2 * (logLik(mixed) - logLik(plain)))
  round(c(LRT = lrt, p = 1 - pchisq(lrt, 1), AIC_mixed = AIC(mixed), AIC_glm = AIC(plain)), 3)
}

# "boundary (singular) fit" messages = random effect SD estimated as 0,
# so the model is basically the same as the normal glm


#### Q1 goals ####

# goals scored, poisson with random intercept for opponent
q1s <- glmer(goals_scored ~ home_away + opponent_rank + (1 | opponent),
             family = poisson, data = matches)

# save the opponent effects now for the figure - later refits change what's stored in q1s
q1s_effects <- ranef(q1s)$opponent[, "(Intercept)"]
sum(residuals(q1s, type = "pearson")^2) / df.residual(q1s)  # should be around 1

summary(q1s)
exp(fixef(q1s))  # rate ratios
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
exp(fixef(q1c))
exp(confint(q1c, parm = "beta_", method = "Wald"))
anova(q1c, update(q1c, . ~ . + home_away:opponent_rank))
drop1(q1c, test = "Chisq")
re_test(q1c, glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches))

# any large pearson residuals? (none outside +/- 2)
sum(abs(residuals(q1s, type = "pearson")) > 2)
sum(abs(residuals(q1c, type = "pearson")) > 2)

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


#### Q2 injuries ####

# binomial glmm, random intercept for club
# backward elimination starting with everything
q2_all <- glmer(injured ~ prev_injuries + age_c + load_c + position + bmi +
                  I(minutes_played / 1000) + (1 | team), family = binomial, data = players)
drop1(q2_all, test = "Chisq")  # minutes out first (convergence warning is only just over tol)
drop1(update(q2_all, . ~ . - I(minutes_played / 1000)), test = "Chisq")  # then bmi
drop1(update(q2_all, . ~ . - I(minutes_played / 1000) - bmi), test = "Chisq")  # then position

q2_main <- update(q2_all, . ~ . - I(minutes_played / 1000) - bmi - position)
anova(q2_main, q2_all)  # all 3 together, p = 0.69
anova(q2_main, update(q2_main, . ~ . + age_c:load_c))  # age x load is significant

# final model
q2 <- glmer(injured ~ prev_injuries + age_c * load_c + (1 | team),
            family = binomial, data = players)

# other interactions + the position part of the question
anova(q2, update(q2, . ~ . + age_c:prev_injuries))
anova(q2, update(q2, . ~ . + load_c:prev_injuries))
anova(q2, update(q2, . ~ . + position))
anova(update(q2, . ~ . + position), update(q2, . ~ . + position * load_c))

re_test(q2, glm(injured ~ prev_injuries + age_c * load_c, family = binomial, data = players))
summary(q2)
exp(fixef(q2))  # odds ratios
exp(confint(q2, parm = "beta_", method = "Wald"))

# load effect at different ages - re-centring age at each age means
# the load_c coefficient is the effect of load at that age
for (a in c(20, 25, 30, 35)) {
  m <- update(q2, data = transform(players, age_c = age - a))
  ci <- exp(confint(m, parm = "load_c", method = "Wald"))
  print(round(c(age = a, OR = exp(fixef(m)[["load_c"]]), lower = ci[1], upper = ci[2]), 2))
}

# no residual plots here - injured is 0/1 so the residuals can only take two values
# and aren't very informative (week 4 notes). the club SD is 0 so this is the same
# model as the logistic glm anyway


#### Q3 minutes played ####

# lmm with random intercept for club
# fitted with ML (REML = FALSE) so we can compare models with anova
q3 <- lmer(minutes_played ~ age_c + position + training_load + (1 | team),
           data = players, REML = FALSE)
drop1(q3, test = "Chisq")  # age isn't significant but we keep it since the question is about age
anova(q3, update(q3, . ~ . + I(age_c^2)))
anova(q3, update(q3, . ~ . + age_c:position))
anova(q3, update(q3, . ~ . + training_load:position))
anova(q3, update(q3, . ~ . + prev_injuries + bmi + injured))
re_test(q3, lm(minutes_played ~ age_c + position + training_load, data = players))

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
tapply(residuals(q3), players$position, sd)
max(fitted(q3))  # compare with the 3960 cap


#### figures ####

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
png("fig_minutes_age.png", width = 6, height = 4, units = "in", res = 200)
par(mar = c(4.5, 4.5, 1, 1))
cols <- c("darkorange", "purple", "steelblue", "forestgreen")  # DEF, FWD, GK, MID
plot(minutes_played ~ jitter(age), data = players, col = cols[position], pch = 19, cex = 0.5,
     ylim = c(0, 4500), xlab = "Age", ylab = "Minutes played")
# marginal fitted values (fixed effects only, no club effect) - week 10 notes
b <- fixef(q3)
pos_effect <- c(0, b[["positionFWD"]], b[["positionGK"]], b[["positionMID"]])  # DEF is the baseline
for (i in 1:4) {
  lines(17:36, b[["(Intercept)"]] + pos_effect[i] + b[["age_c"]] * (17:36 - 25) + b[["training_load"]] * 3,
        col = cols[i], lwd = 2)
}
legend("top", legend = levels(players$position), col = cols, pch = 19, lwd = 2,
       horiz = TRUE, bty = "n", cex = 0.8)
dev.off()
