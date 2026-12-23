# Q2: Which factors are linked to injury, and is position linked to training load?
# Poisson GLMs: (A) injury rate model with an offset, (B) log-linear models for position x load

pl <- read.csv("league_players.csv")
pl$position <- factor(pl$position, levels = c("DEF", "GK", "MID", "FWD"))
# same age groups as the playing time analysis
pl$age_grp <- cut(pl$age, c(16, 21, 25, 29, 36), labels = c("17-21", "22-25", "26-29", "30+"))


# 1 Explore
mean(pl$injured)                                   # 18.5% of players injured
tapply(pl$injured, pl$age_grp, mean)
tapply(pl$injured, pl$training_load, mean)
tapply(pl$injured, pl$prev_injuries, mean)
tapply(pl$injured, pl$position, mean)
tapply(pl$minutes_played, pl$injured, mean)        # injured players did not play fewer minutes
table(pl$position, pl$training_load)


# 2 Part A - injury rate model
# injured is 0/1, so the deviance and residuals of a player-level model say nothing about fit (Week 4).
# Group players with the same age group, load and injury history:
# y = number injured, n = number of players, offset log(n) gives the rate per player (Week 5)
inj <- aggregate(cbind(injured, n = 1) ~ age_grp + training_load + prev_injuries, data = pl, FUN = sum)
nrow(inj); summary(inj$n)

# Exposure: per player or per minute played?
# if minutes were the right exposure, the coefficient of log(minutes) would be close to 1
IN.min <- glm(injured ~ age_grp + training_load + prev_injuries + log(minutes_played),
              family = poisson, data = pl)
confint(IN.min)["log(minutes_played)", ]           # includes 0 but not 1, so use players

# Model selection
IN.int <- glm(injured ~ (age_grp + training_load + prev_injuries)^2 + offset(log(n)),
              family = poisson, data = inj)
drop1(IN.int, test = "Chisq")                      # no two-way interaction needed
IN.glm <- glm(injured ~ age_grp + training_load + prev_injuries + offset(log(n)),
              family = poisson, data = inj)
anova(IN.glm, IN.int, test = "Chisq")              # all interactions together
drop1(IN.glm, test = "Chisq")                      # all three main effects kept
AIC(IN.int, IN.glm)

# are straight-line effects of load and previous injuries enough?
IN.loadf <- update(IN.glm, . ~ . - training_load + factor(training_load))
IN.prevf <- update(IN.glm, . ~ . - prev_injuries + factor(prev_injuries))
anova(IN.glm, IN.loadf, test = "Chisq")
anova(IN.glm, IN.prevf, test = "Chisq")
AIC(IN.glm, IN.loadf, IN.prevf)

# other variables - tested on the player-level data (same estimates as the grouped model)
IN.pl <- glm(injured ~ age_grp + training_load + prev_injuries, family = poisson, data = pl)
all.equal(coef(IN.pl), coef(IN.glm))
add1(IN.pl, ~ . + position + bmi + minutes_played, test = "Chisq")


# 3 Part A results - rate ratios (= relative risks) with 95% CIs
summary(IN.glm)
round(exp(cbind(RR = coef(IN.glm), confint(IN.glm))), 3)
# does the load effect differ by age? (the logistic models in the group find an age x load interaction)
IN.agel <- glm(injured ~ age_grp + age_grp:training_load + prev_injuries + offset(log(n)),
               family = poisson, data = inj)
anova(IN.glm, IN.agel, test = "Chisq")             # same test as age_grp:training_load
round(exp(cbind(RR = coef(IN.agel), confint(IN.agel))), 2)   # load rate ratio within each age group
# predicted risk for a 22-25 year old on load 3, by number of previous injuries
nd <- data.frame(age_grp = factor("22-25", levels = levels(pl$age_grp)),
                 training_load = 3, prev_injuries = 0:4, n = 1)
round(predict(IN.glm, nd, type = "response"), 3)


# 4 Part A goodness of fit and diagnostics
deviance(IN.glm); IN.glm$df.res
1 - pchisq(deviance(IN.glm), IN.glm$df.res)
sum(fitted(IN.glm) < 5)                            # every group has a fitted count below 5
phi <- sum(residuals(IN.glm, type = "pearson")^2) / IN.glm$df.res
phi                                                # below 1: no overdispersion
range(fitted(IN.glm) / inj$n)                      # fitted risks stay below 1
sum(abs(rstandard(IN.glm)) > 2)
n.c <- nrow(inj); p <- length(coef(IN.glm))
sum(hatvalues(IN.glm) > 2 * p / n.c); max(hatvalues(IN.glm))
max(cooks.distance(IN.glm)); 8 / (n.c - 2 * p)

# comparison with a binomial (logistic) GLM on the same groups
IN.bin <- glm(cbind(injured, n - injured) ~ age_grp + training_load + prev_injuries,
              family = binomial, data = inj)
drop1(IN.bin, test = "Chisq")

# sensitivity - age in exact years instead of groups
IN.age <- glm(injured ~ age + training_load + prev_injuries, family = poisson, data = pl)
IN.age.int <- update(IN.age, . ~ . + age:training_load)
anova(IN.age, IN.age.int, test = "Chisq")          # interaction appears with exact ages
sum(fitted(IN.age.int) > 1); max(fitted(IN.age.int))   # but some fitted "risks" go above 1
# the final model can also go above 1 outside the data
predict(IN.glm, data.frame(age_grp = factor("30+", levels = levels(pl$age_grp)),
                           training_load = 4, prev_injuries = 4, n = 1), type = "response")
table(pl$training_load[pl$age_grp == "30+" & pl$prev_injuries == 4])   # no such player


# 5 Part B - is position linked to training load? (log-linear models, Weeks 6 and 8)
pt <- as.data.frame(table(position = pl$position, load = pl$training_load))
PL.ind <- glm(Freq ~ position + load, family = poisson, data = pt)    # independence
deviance(PL.ind); PL.ind$df.res
1 - pchisq(deviance(PL.ind), PL.ind$df.res)
chisq.test(table(pl$position, pl$training_load))   # Pearson X2 test of association
round(matrix(fitted(PL.ind), 4, dimnames = list(levels(pl$position), 1:5)), 1)   # 2 cells below 5

# merge loads 1 and 2 so that every expected count is at least 5
pl$load4 <- cut(pl$training_load, c(0, 2, 3, 4, 5), labels = c("1-2", "3", "4", "5"))
pt4 <- as.data.frame(table(position = pl$position, load = pl$load4))
PL.ind4 <- glm(Freq ~ position + load, family = poisson, data = pt4)
deviance(PL.ind4); PL.ind4$df.res
1 - pchisq(deviance(PL.ind4), PL.ind4$df.res)
chisq.test(table(pl$position, pl$load4))
min(fitted(PL.ind4))
round(matrix(rstandard(PL.ind4), 4, dimnames = list(levels(pl$position), levels(pl$load4))), 2)
round(prop.table(table(pl$position, pl$load4), 1), 2)
tapply(pl$training_load, pl$position, mean)

# three-way table position x load x injured:
# is injury conditionally independent of position, given load?
pt3 <- as.data.frame(table(position = pl$position, load = pl$load4, injured = pl$injured))
PLI.ci <- glm(Freq ~ position * load + load * injured, family = poisson, data = pt3)
PLI.sat <- glm(Freq ~ position * load * injured, family = poisson, data = pt3)
anova(PLI.ci, PLI.sat, test = "Chisq")
min(fitted(PLI.ci))


# 6 Figures
# Figure - predicted injury risk, and training load by position
png("fig_injury_model.png", width = 1800, height = 750, res = 200)
par(mfrow = c(1, 2), las = 1, mar = c(5, 4.5, 4, 1))
obs <- tapply(pl$injured, pl$prev_injuries, mean)
cnt <- table(pl$prev_injuries)
plot(0:4, obs, pch = 19, cex = sqrt(cnt) / 6, ylim = c(0, 1),
     xlab = "Previous injuries (last 3 seasons)", ylab = "Proportion injured",
     main = "Injury risk at training load 3")
cols <- c("black", "blue", "darkgreen", "red")
for (k in 1:4) {
  nd <- data.frame(age_grp = factor(levels(pl$age_grp)[k], levels = levels(pl$age_grp)),
                   training_load = 3, prev_injuries = seq(0, 4, 0.1), n = 1)
  lines(nd$prev_injuries, predict(IN.glm, nd, type = "response"), col = cols[k], lty = k)
}
abline(h = 1, lty = 3)                             # a risk cannot go above 1
legend("topleft", c(paste("age", levels(pl$age_grp)), "observed (all players)"),
       lty = c(1:4, NA), pch = c(NA, NA, NA, NA, 19), col = c(cols, "black"), cex = 0.7, bty = "n")
barplot(t(prop.table(table(pl$position, pl$load4), 1)), beside = TRUE,
        col = gray(c(0.9, 0.7, 0.45, 0.2)), ylim = c(0, 0.65),
        xlab = "Position", ylab = "Proportion of players", main = "Training load by position")
legend("top", paste("load", levels(pl$load4)), fill = gray(c(0.9, 0.7, 0.45, 0.2)),
       cex = 0.7, bty = "n", ncol = 4)
dev.off()

# Figure - diagnostics for the injury rate model
png("fig_injury_diagnostics.png", width = 1800, height = 600, res = 200)
par(mfrow = c(1, 3))
plot(fitted(IN.glm), rstandard(IN.glm), xlab = "Fitted number injured",
     ylab = "Standardised deviance residuals", main = "Residuals vs fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
qqnorm(rstandard(IN.glm), main = "Normal Q-Q")
qqline(rstandard(IN.glm))
plot(cooks.distance(IN.glm), type = "h", xlab = "Group", ylab = "Cook's distance",
     main = "Cook's distance")
abline(h = 8 / (n.c - 2 * p), lty = 2)
dev.off()
