# Q3: Does playing time vary across positions and age groups?
# Poisson GLM (log link) for minutes played, corrected for overdispersion

library(MASS)                                      # for glm.nb

pl <- read.csv("league_players.csv")
pl$position <- factor(pl$position, levels = c("DEF", "GK", "MID", "FWD"))
# same age groups as the injury analysis
pl$age_grp <- cut(pl$age, c(16, 21, 25, 29, 36), labels = c("17-21", "22-25", "26-29", "30+"))


# 1 Explore - minutes are counts, but is the variance close to the mean?
mean(pl$minutes_played); var(pl$minutes_played)    # variance is about 200 times the mean
tapply(pl$minutes_played, pl$position, mean)
tapply(pl$minutes_played, pl$age_grp, mean)
sum(pl$minutes_played == 3960)                     # players on the data maximum of 3960 minutes


# 2 Ordinary Poisson model - check the fit before testing anything (Week 4)
MN.pois <- glm(minutes_played ~ position + age_grp + training_load, family = poisson, data = pl)
deviance(MN.pois); MN.pois$df.res                  # deviance far bigger than its df
1 - pchisq(deviance(MN.pois), MN.pois$df.res)
phi <- sum(residuals(MN.pois, type = "pearson")^2) / MN.pois$df.res
phi                                                # dispersion about 150 (Week 5)
drop1(MN.pois, test = "Chisq")                     # with phi = 1 every term looks significant


# 3 Model selection - estimate phi (quasi-Poisson) and use F-tests (Week 5)
MN.int <- glm(minutes_played ~ position * age_grp + training_load, family = quasipoisson, data = pl)
MN.add <- glm(minutes_played ~ position + age_grp + training_load, family = quasipoisson, data = pl)
anova(MN.add, MN.int, test = "F")                  # position x age group interaction not needed
MN.glm <- glm(minutes_played ~ position + training_load, family = quasipoisson, data = pl)
anova(MN.glm, MN.add, test = "F")                  # age group not needed
drop1(MN.glm, test = "F")                          # position and load kept
# age in years (straight line or curve) instead of groups
anova(MN.glm, update(MN.glm, . ~ . + age), test = "F")
anova(MN.glm, update(MN.glm, . ~ . + age + I(age^2)), test = "F")
# is a straight line in training load enough?
anova(MN.glm, update(MN.glm, . ~ . - training_load + factor(training_load)), test = "F")

# same standard errors as the Poisson fit with summary(..., dispersion = phi)
MN.p <- glm(minutes_played ~ position + training_load, family = poisson, data = pl)
phi.p <- sum(residuals(MN.p, type = "pearson")^2) / MN.p$df.res
summary(MN.p, dispersion = phi.p)$coefficients


# 4 Results - ratios of mean minutes with 95% CIs
summary(MN.glm)
round(exp(cbind(ratio = coef(MN.glm), confint(MN.glm))), 3)
nd <- data.frame(position = factor(levels(pl$position), levels = levels(pl$position)), training_load = 3)
round(predict(MN.glm, nd, type = "response"))      # expected minutes at load 3
# compare with the normal linear model (playing_time.R)
MP.lm <- lm(minutes_played ~ position + training_load, data = pl)
round(cbind(poisson = predict(MN.glm, nd, type = "response"), linear = predict(MP.lm, nd)))


# 5 Goodness of fit and diagnostics
summary(MN.glm)$dispersion
# quasi-Poisson assumes variance = phi x mean - check by splitting the fitted values into 5 groups
f <- fitted(MN.glm)
grp5 <- cut(f, quantile(f, 0:5 / 5), include.lowest = TRUE)
v.check <- data.frame(mean = tapply(f, grp5, mean),
                      var = tapply((pl$minutes_played - f)^2, grp5, mean))
v.check$ratio <- v.check$var / v.check$mean
v.check                                            # variance roughly constant, ratio falls
sum(abs(rstandard(MN.glm)) > 2)
n <- nrow(pl); p <- length(coef(MN.glm))
sum(hatvalues(MN.glm) > 2 * p / n)                 # the 62 goalkeepers
table(pl$position[hatvalues(MN.glm) > 2 * p / n])
max(cooks.distance(MN.glm)); 8 / (n - 2 * p)
big.cd <- which(cooks.distance(MN.glm) > 8 / (n - 2 * p))
pl[big.cd, ]
range(fitted(MN.glm))                              # fitted values stay below the 3960 maximum

# negative binomial GLM (Week 5) as a check - same conclusions?
MN.nb <- glm.nb(minutes_played ~ position + age_grp + training_load, data = pl)
drop1(MN.nb, test = "Chisq")
AIC(MN.pois, MN.nb)
round(exp(coef(glm.nb(minutes_played ~ position + training_load, data = pl))), 3)


# 6 Sensitivity - without the players on the maximum, and without the players above the Cook's guide
MN.cap <- update(MN.glm, data = pl[pl$minutes_played < 3960, ])
round(exp(cbind(all = coef(MN.glm), without_max = coef(MN.cap))), 3)
round(exp(confint(MN.cap)), 3)
round(exp(cbind(all = coef(MN.glm), without_cd = coef(update(MN.glm, data = pl[-big.cd, ])))), 3)


# 7 Figures
# Figure - expected minutes by position and load, and the variance check
png("fig_minutes_poisson.png", width = 1800, height = 750, res = 200)
par(mfrow = c(1, 2), las = 1, mar = c(5, 5.5, 4, 1))
cols <- c("black", "red", "blue", "darkgreen")
obs <- tapply(pl$minutes_played, list(pl$training_load, pl$position), mean)
matplot(1:5, obs, pch = 1:4, col = cols, ylim = c(1500, 4000), xlab = "Training load",
        ylab = "", main = "Minutes by position and load")
title(ylab = "Minutes played", line = 4)
for (k in 1:4) {
  nd.k <- data.frame(position = factor(levels(pl$position)[k], levels = levels(pl$position)),
                     training_load = seq(1, 5, 0.1))
  lines(nd.k$training_load, predict(MN.glm, nd.k, type = "response"), col = cols[k])
}
abline(h = 3960, lty = 3)                          # the 3960-minute maximum
legend("bottomright", levels(pl$position), pch = 1:4, lty = 1, col = cols, cex = 0.7, bty = "n", ncol = 4)
plot(v.check$mean, v.check$var / 1000, pch = 19, xlim = c(1800, 3500), ylim = c(0, 600),
     xlab = "Mean of fitted minutes (group of 124 players)", ylab = "",
     main = "Variance check")
title(ylab = "Residual variance (thousands)", line = 4)
abline(0, summary(MN.glm)$dispersion / 1000, lty = 2)        # quasi-Poisson: variance = phi x mean
abline(h = mean((pl$minutes_played - f)^2) / 1000, lty = 3)  # constant variance (linear model)
legend("bottomleft", c("observed", "variance = phi x mean", "constant variance"),
       pch = c(19, NA, NA), lty = c(NA, 2, 3), cex = 0.7, bty = "n")
dev.off()

# Figure - diagnostics: ordinary Poisson (left) against quasi-Poisson
png("fig_minutes_poisson_diagnostics.png", width = 2000, height = 520, res = 200)
par(mfrow = c(1, 4))
plot(fitted(MN.p), residuals(MN.p, type = "pearson"), xlab = "Fitted minutes",
     ylab = "Pearson residuals", main = "Ordinary Poisson")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
plot(fitted(MN.glm), rstandard(MN.glm), xlab = "Fitted minutes",
     ylab = "Standardised deviance residuals", main = "Quasi-Poisson")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
qqnorm(rstandard(MN.glm), main = "Normal Q-Q")
qqline(rstandard(MN.glm))
plot(cooks.distance(MN.glm), type = "h", xlab = "Player", ylab = "Cook's distance",
     main = "Cook's distance")
abline(h = 8 / (n - 2 * p), lty = 2)
dev.off()
