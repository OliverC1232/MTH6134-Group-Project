# Goals: How do venue and opponent strength affect the goals Ashford score and concede?
# Poisson GLMs for goals scored and goals conceded

library(MASS)
set.seed(6134)    # fixes the jitter so the figures are the same every run

matches <- read.csv("ashford_matches.csv")
matches$home_away <- factor(matches$home_away, levels = c("Away", "Home"))
str(matches)


# 1 Explore
# for Poisson data the mean and variance should be roughly equal
aggregate(cbind(goals_scored, goals_conceded) ~ home_away, data = matches, FUN = mean)
aggregate(cbind(goals_scored, goals_conceded) ~ home_away, data = matches, FUN = var)
table(matches$goals_scored)
matches[matches$goals_scored == 8, ]    # the 8-0 win

# Figure 1
png("fig1_goals_vs_rank.png", width = 1600, height = 700, res = 200)
par(mfrow = c(1, 2))
cols <- ifelse(matches$home_away == "Home", "darkblue", "darkorange")
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_scored, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals scored", main = "Goals scored")
legend("topleft", c("Home", "Away"), col = c("darkblue", "darkorange"), pch = 16, bty = "n")
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_conceded, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals conceded", main = "Goals conceded")
dev.off()


# 2 Goals scored - model selection
# Poisson with log link, no offset needed since every match is 90 mins
GS.int <- glm(goals_scored ~ home_away * opponent_rank, family = poisson, data = matches)
anova(GS.int, test = "Chisq")    # interaction not significant, drop it

GS.glm <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = matches)
drop1(GS.glm, test = "Chisq")    # keep both main effects

# check if rank needs a quadratic term
GS.quad <- update(GS.glm, . ~ . + I(opponent_rank^2))
anova(GS.glm, GS.quad, test = "Chisq")
AIC(GS.int, GS.glm, GS.quad)    # quadratic lowers AIC slightly, see the check without the 8-0 below

summary(GS.glm)

# 3 Goals scored - fit and diagnostics
# goodness of fit - residual deviance vs chi-squared on its df
pchisq(deviance(GS.glm), df.residual(GS.glm), lower.tail = FALSE)

# estimate phi as the Pearson statistic over the residual df
phi <- sum(residuals(GS.glm, type = "pearson")^2) / df.residual(GS.glm)
phi

# leverages above 2p/n, Cook's distance above 8/(n-2p)
n <- nrow(matches)
p <- length(coef(GS.glm))
which(hatvalues(GS.glm) > 2 * p / n)
which(cooks.distance(GS.glm) > 8 / (n - 2 * p))
win8 <- which(matches$goals_scored == 8)    # the 8-0 is match 8
cooks.distance(GS.glm)[win8]
big <- which(abs(rstandard(GS.glm)) > 2)    # matches 7 and 8
rstandard(GS.glm)[big]

# Figure 2
png("fig2_diagnostics.png", width = 1600, height = 700, res = 200)
par(mfrow = c(1, 2))
plot(fitted(GS.glm), rstandard(GS.glm), xlab = "Fitted values",
     ylab = "Standardised deviance residuals", main = "Residuals vs fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
text(fitted(GS.glm)[big], rstandard(GS.glm)[big], labels = big, pos = 2)
plot(cooks.distance(GS.glm), type = "h", xlab = "Match number",
     ylab = "Cook's distance", main = "Cook's distance")
abline(h = 8 / (n - 2 * p), lty = 2)
dev.off()

# 4 Sensitivity - refit without the 8-0 match to see how much it matters
GS.no8 <- update(GS.glm, data = matches[-win8, ])
summary(GS.no8)
drop1(GS.no8, test = "Chisq")
# is the curved rank effect only there because of the 8-0?
GS.quad.no8 <- update(GS.no8, . ~ . + I(opponent_rank^2))
anova(GS.no8, GS.quad.no8, test = "Chisq")
AIC(GS.no8, GS.quad.no8)

# 5 Goals scored - results
# rate ratios with 95% CIs
exp(cbind(RR = coef(GS.glm), confint(GS.glm)))
exp(cbind(RR = coef(GS.no8), confint(GS.no8)))

# rate ratio from top of the table to the bottom (23 places)
exp(23 * c(coef(GS.glm)[3], confint(GS.glm)[3, ]))

# expected goals against rank 1, 12 and 24, away and home
new.data <- data.frame(home_away = factor(rep(c("Away", "Home"), 3), levels = c("Away", "Home")),
                       opponent_rank = c(1, 1, 12, 12, 24, 24))
pred <- predict(GS.glm, newdata = new.data, se.fit = TRUE)
cbind(new.data,
      expected = exp(pred$fit),
      lower = exp(pred$fit - 1.96 * pred$se.fit),
      upper = exp(pred$fit + 1.96 * pred$se.fit))


# 6 Goals conceded - same steps
GC.int <- glm(goals_conceded ~ home_away * opponent_rank, family = poisson, data = matches)
anova(GC.int, test = "Chisq")

GC.glm <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches)
drop1(GC.glm, test = "Chisq")
AIC(GC.int, GC.glm)
summary(GC.glm)    # note Wald p-value for home is 0.056 but LRT gives 0.0496

pchisq(deviance(GC.glm), df.residual(GC.glm), lower.tail = FALSE)
phi.GC <- sum(residuals(GC.glm, type = "pearson")^2) / df.residual(GC.glm)
phi.GC    # less than 1 so underdispersed, Poisson SEs are conservative
which(cooks.distance(GC.glm) > 8 / (n - 2 * p))

exp(cbind(RR = coef(GC.glm), confint(GC.glm)))
exp(23 * c(coef(GC.glm)[3], confint(GC.glm)[3, ]))
# expected goals conceded away to the champions and at home to the bottom club
predict(GC.glm, newdata = data.frame(home_away = factor(c("Away", "Home"), levels = c("Away", "Home")),
                                     opponent_rank = c(1, 24)), type = "response")

# 7 Figures
# Figure 3 - Figure 1 with the fitted Poisson curves added
# expected goals from each model across the rank range, home and away
rank.grid <- 1:24
home.grid <- data.frame(home_away = factor("Home", levels = c("Away", "Home")), opponent_rank = rank.grid)
away.grid <- data.frame(home_away = factor("Away", levels = c("Away", "Home")), opponent_rank = rank.grid)

png("fig3_fitted_curves.png", width = 1600, height = 700, res = 200)
par(mfrow = c(1, 2))
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_scored, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals scored", main = "Goals scored")
lines(rank.grid, predict(GS.glm, newdata = home.grid, type = "response"), col = "darkblue", lwd = 2)
lines(rank.grid, predict(GS.glm, newdata = away.grid, type = "response"), col = "darkorange", lwd = 2)
legend("topleft", c("Home", "Away"), col = c("darkblue", "darkorange"), pch = 16, lwd = 2, bty = "n")
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_conceded, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals conceded", main = "Goals conceded")
lines(rank.grid, predict(GC.glm, newdata = home.grid, type = "response"), col = "darkblue", lwd = 2)
lines(rank.grid, predict(GC.glm, newdata = away.grid, type = "response"), col = "darkorange", lwd = 2)
dev.off()


# all three figures in one pdf (same seed so the jitter matches the pngs)
set.seed(6134)
pdf("goals_figures.pdf", width = 8, height = 3.8)
par(mfrow = c(1, 2), oma = c(0, 0, 1.5, 0))

# Figure 1
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_scored, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals scored", main = "Goals scored")
legend("topleft", c("Home", "Away"), col = c("darkblue", "darkorange"), pch = 16, bty = "n")
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_conceded, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals conceded", main = "Goals conceded")
mtext("Figure 1: Goals per match against opponent rank", outer = TRUE, font = 2)

# Figure 2
plot(fitted(GS.glm), rstandard(GS.glm), xlab = "Fitted values",
     ylab = "Standardised deviance residuals", main = "Residuals vs fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
text(fitted(GS.glm)[big], rstandard(GS.glm)[big], labels = big, pos = 2)
plot(cooks.distance(GS.glm), type = "h", xlab = "Match number",
     ylab = "Cook's distance", main = "Cook's distance")
abline(h = 8 / (n - 2 * p), lty = 2)
mtext("Figure 2: Diagnostics for the goals scored model", outer = TRUE, font = 2)

# Figure 3
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_scored, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals scored", main = "Goals scored")
lines(rank.grid, predict(GS.glm, newdata = home.grid, type = "response"), col = "darkblue", lwd = 2)
lines(rank.grid, predict(GS.glm, newdata = away.grid, type = "response"), col = "darkorange", lwd = 2)
legend("topleft", c("Home", "Away"), col = c("darkblue", "darkorange"), pch = 16, lwd = 2, bty = "n")
plot(jitter(matches$opponent_rank, 0.3), jitter(matches$goals_conceded, 0.3), col = cols, pch = 16,
     xlab = "Opponent final rank (1 = strongest)", ylab = "Goals conceded", main = "Goals conceded")
lines(rank.grid, predict(GC.glm, newdata = home.grid, type = "response"), col = "darkblue", lwd = 2)
lines(rank.grid, predict(GC.glm, newdata = away.grid, type = "response"), col = "darkorange", lwd = 2)
mtext("Figure 3: Fitted Poisson curves, home and away", outer = TRUE, font = 2)
dev.off()
