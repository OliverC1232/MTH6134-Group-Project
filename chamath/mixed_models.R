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

# LRT for the random effect, mixed model vs the same glm without it
# p-value halved because the SD can't go below 0
re_test <- function(mixed, plain) {
  lrt <- max(0, as.numeric(2 * (logLik(mixed) - logLik(plain))))
  c(LRT = lrt, p = 0.5 * pchisq(lrt, df = 1, lower.tail = FALSE))
}

# "boundary (singular) fit" messages = random effect SD estimated as 0,
# so the model is basically the same as the normal glm


#### Q1 goals ####

# goals scored, poisson with random intercept for opponent
q1s <- glmer(goals_scored ~ home_away + opponent_rank + (1 | opponent),
             family = poisson, data = matches)

# get the opponent effects for the figure and the dispersion now -
# we found the later refits/confint change what's stored in q1s
q1s_effects <- ranef(q1s, condVar = TRUE)
sum(residuals(q1s, type = "pearson")^2) / df.residual(q1s)  # should be around 1

summary(q1s)
exp(fixef(q1s))  # rate ratios
exp(confint(q1s, parm = "beta_", method = "Wald"))

# interaction? (no, p = 0.56)
anova(q1s, update(q1s, . ~ . + home_away:opponent_rank))
# both main effects needed - ignore the convergence warning, it's for one of the reduced models
drop1(q1s, test = "Chisq")
re_test(q1s, glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = matches))
confint(q1s, parm = "theta_")  # CI for opponent SD

# goals conceded, same thing
q1c <- glmer(goals_conceded ~ home_away + opponent_rank + (1 | opponent),
             family = poisson, data = matches)
sum(residuals(q1c, type = "pearson")^2) / df.residual(q1c)
exp(fixef(q1c))
exp(confint(q1c, parm = "beta_", method = "Wald"))
anova(q1c, update(q1c, . ~ . + home_away:opponent_rank))
drop1(q1c, test = "Chisq")
re_test(q1c, glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches))
confint(q1c, parm = "theta_")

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
confint(q2, parm = "theta_")

# load effect at different ages - re-centring age at each age means
# the load_c coefficient is the effect of load at that age
for (a in c(20, 25, 30, 35)) {
  m <- update(q2, data = transform(players, age_c = age - a))
  ci <- exp(confint(m, parm = "load_c", method = "Wald"))
  print(round(c(age = a, OR = exp(fixef(m)[["load_c"]]), lower = ci[1], upper = ci[2]), 2))
}

# binned residuals, 20 bins of 31 players sorted by fitted probability
fit <- fitted(q2)
bins <- cut(rank(fit, ties.method = "first"), 20)
bin_fit <- tapply(fit, bins, mean)
bin_res <- tapply(players$injured - fit, bins, mean)
band <- 2 * sqrt(tapply(fit * (1 - fit), bins, mean) / 31)
sum(abs(bin_res) > band)  # how many bins are outside the bands
plot(bin_fit, bin_res, pch = 19, ylim = c(-0.25, 0.25),
     xlab = "Fitted probability", ylab = "Average residual", main = "Binned residuals")
lines(bin_fit, band, lty = 2)
lines(bin_fit, -band, lty = 2)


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
confint(q3, parm = "theta_")

# refit with REML for the final estimates
q3 <- update(q3, REML = TRUE)
summary(q3)
confint(q3, parm = "beta_", method = "Wald")
vc <- as.data.frame(VarCorr(q3))
vc$vcov[1] / sum(vc$vcov)  # proportion of variance from clubs

# checks
plot(fitted(q3), residuals(q3), xlab = "Fitted minutes", ylab = "Residual")
abline(h = 0)
qqnorm(residuals(q3))
qqline(residuals(q3))
shapiro.test(residuals(q3))
tapply(residuals(q3), players$position, sd)
max(fitted(q3))  # compare with the 3960 cap


#### figures ####

# dot = estimated effect, line = 95% interval, dashed line = average
effect_plot <- function(effects, labels, xlab) {
  e <- as.data.frame(effects)
  o <- order(e$condval)
  low <- e$condval - 1.96 * e$condsd
  high <- e$condval + 1.96 * e$condsd
  par(mar = c(4.5, 8, 1, 1))
  plot(e$condval[o], seq_along(o), xlim = range(low, high), pch = 19, yaxt = "n",
       xlab = xlab, ylab = "", cex.axis = 0.8)
  segments(low[o], seq_along(o), high[o], seq_along(o))
  abline(v = 0, lty = 2, col = "grey50")
  axis(2, at = seq_along(o), labels = labels[o], las = 1, cex.axis = 0.7)
}

png("fig_opponent_effects.png", width = 4.5, height = 5, units = "in", res = 200)
effect_plot(q1s_effects, paste("Rank", levels(matches$opponent)),
            "Goals scored vs expected (log scale)")
dev.off()

png("fig_club_effects.png", width = 4.5, height = 5, units = "in", res = 200)
effect_plot(ranef(q3, condVar = TRUE), levels(players$team),
            "Minutes vs an average club")
dev.off()

# minutes vs age with fitted lines for each position (at load 3)
png("fig_minutes_age.png", width = 6, height = 4, units = "in", res = 200)
par(mar = c(4.5, 4.5, 1, 1))
cols <- c("darkorange", "purple", "steelblue", "forestgreen")  # DEF, FWD, GK, MID
plot(minutes_played ~ jitter(age), data = players, col = cols[position], pch = 19, cex = 0.5,
     ylim = c(0, 4500), xlab = "Age", ylab = "Minutes played")
for (i in 1:4) {
  new <- data.frame(age_c = 17:36 - 25, training_load = 3,
                    position = factor(levels(players$position)[i], levels = levels(players$position)))
  lines(17:36, predict(q3, newdata = new, re.form = NA), col = cols[i], lwd = 2)
}
legend("top", legend = levels(players$position), col = cols, pch = 19, lwd = 2,
       horiz = TRUE, bty = "n", cex = 0.8)
dev.off()
