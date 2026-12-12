# Playing time: Does playing time vary across positions and age groups?
# Normal linear model for minutes played

library(MASS)

pl <- read.csv("league_players.csv")
pl$position <- factor(pl$position, levels = c("DEF", "GK", "MID", "FWD"))
# same age groups as the injury figure in the EDA
pl$age_grp <- cut(pl$age, c(16, 21, 25, 29, 36), labels = c("17-21", "22-25", "26-29", "30+"))


# 1 Explore
summary(pl$minutes_played)
tapply(pl$minutes_played, pl$position, mean)
tapply(pl$minutes_played, pl$age_grp, mean)
tapply(pl$minutes_played, list(pl$position, pl$age_grp), mean)
table(pl$position, pl$age_grp)
tapply(pl$minutes_played, pl$position, sd)      # spreads are similar across positions
sum(pl$minutes_played == 3960)                  # players on the maximum
table(pl$position[pl$minutes_played == 3960])   # mostly goalkeepers

# Figure - minutes by position and by age group
png("fig_minutes_boxplots.png", width = 1600, height = 700, res = 200)
par(mfrow = c(1, 2))
boxplot(minutes_played ~ position, data = pl, col = "lightblue",
        xlab = "Position", ylab = "Minutes played", main = "By position")
boxplot(minutes_played ~ age_grp, data = pl, col = "lightblue",
        xlab = "Age group", ylab = "Minutes played", main = "By age group")
dev.off()


# 2 Model selection - F-tests on nested linear models
# training load is included because it is strongly related to minutes
MP.int <- lm(minutes_played ~ position * age_grp + training_load, data = pl)
MP.add <- lm(minutes_played ~ position + age_grp + training_load, data = pl)
anova(MP.add, MP.int)              # position x age group interaction not needed
drop1(MP.add, test = "F")          # age group not needed, position and load kept

MP.lm <- lm(minutes_played ~ position + training_load, data = pl)
anova(MP.lm, MP.add)               # F-test for age group
drop1(MP.lm, test = "F")          # position and load both kept in the final model
# age as a straight line instead of groups gives the same answer
drop1(lm(minutes_played ~ position + age + training_load, data = pl), test = "F")

# 3 Results
summary(MP.lm)
cbind(est = coef(MP.lm), confint(MP.lm))


# 4 Fit and diagnostics
n <- nrow(pl)
p <- length(coef(MP.lm))
sum(abs(rstandard(MP.lm)) > 2)
which(hatvalues(MP.lm) > 2 * p / n)           # these are the goalkeepers (smallest group)
max(cooks.distance(MP.lm)); 8 / (n - 2 * p)
big.cd <- which(cooks.distance(MP.lm) > 8 / (n - 2 * p))
pl[big.cd, ]                                  # 4 players just above the guide
range(fitted(MP.lm))                          # all below the 3960 cap

# Box-Cox - does the response need transforming?
bc <- boxcox(MP.lm, lambda = seq(0, 2.5, 0.01))
bc$x[which.max(bc$y)]
range(bc$x[bc$y > max(bc$y) - qchisq(0.95, 1) / 2])   # 95% CI includes 1, so no transformation

# Figure - diagnostics
png("fig_minutes_diagnostics.png", width = 1800, height = 600, res = 200)
par(mfrow = c(1, 3))
plot(fitted(MP.lm), rstandard(MP.lm), xlab = "Fitted values",
     ylab = "Standardised residuals", main = "Residuals vs fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
qqnorm(rstandard(MP.lm), main = "Normal Q-Q")
qqline(rstandard(MP.lm))
plot(cooks.distance(MP.lm), type = "h", xlab = "Player", ylab = "Cook's distance",
     main = "Cook's distance")
abline(h = 8 / (n - 2 * p), lty = 2)
dev.off()


# 5 Sensitivity - refit without the 16 players on the 3960 maximum,
# and without the players above the Cook's distance guide
MP.cap <- update(MP.lm, data = pl[pl$minutes_played < 3960, ])
cbind(all = coef(MP.lm), without_max = coef(MP.cap))
confint(MP.cap)

# refit without the 4 players above the Cook's distance guide
cbind(all = coef(MP.lm), without_4 = coef(update(MP.lm, data = pl[-big.cd, ])))
