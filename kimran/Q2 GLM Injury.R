# Q2: Key factors in player injury risk, and the position-training load link
library(MASS)
pl <- read.csv("league_players.csv")
pl$position <- factor(pl$position, levels = c("DEF", "GK", "MID", "FWD"))

# 1 Explore
mean(pl$injured); table(pl$injured)
round(tapply(pl$injured, pl$prev_injuries, mean), 3); table(pl$prev_injuries)
round(tapply(pl$injured, pl$training_load, mean), 3); table(pl$training_load)
round(tapply(pl$injured, pl$position, mean), 3); table(pl$position)
pl$age_grp <- cut(pl$age, c(16, 22, 26, 30, 36))
round(tapply(pl$injured, pl$age_grp, mean), 3); table(pl$age_grp)
round(tapply(pl$training_load, pl$position, mean), 2)
table(pl$position, pl$training_load)
# Age x load: injury rate by younger/older and low/high load
pl$older <- ifelse(pl$age >= 27, "27+", "<27"); pl$highload <- ifelse(pl$training_load >= 4, "4-5", "1-3")
round(tapply(pl$injured, list(pl$older, pl$highload), mean), 3); table(pl$older, pl$highload)

# 2 Main effects selection
inj.full <- glm(injured ~ age + minutes_played + training_load + prev_injuries + bmi + position,
                family = binomial, data = pl)
drop1(inj.full, test = "Chisq")
inj.M4 <- step(inj.full, trace = 0); formula(inj.M4)
anova(inj.M4, inj.full, test = "Chisq")

# 3 Interactions
inj.int2 <- glm(injured ~ (age + training_load + prev_injuries)^2, family = binomial, data = pl)
drop1(inj.int2, test = "Chisq")
inj.final <- glm(injured ~ age * training_load + prev_injuries, family = binomial, data = pl)
anova(inj.M4, inj.final, test = "Chisq"); AIC(inj.M4, inj.final)
# Check numeric coding of load and previous injuries
anova(inj.final, glm(injured ~ age * factor(training_load) + prev_injuries, family = binomial, data = pl), test = "Chisq")
anova(inj.final, glm(injured ~ age * training_load + factor(prev_injuries), family = binomial, data = pl), test = "Chisq")
# Position: on its own, added to final model, and interacting with load
anova(glm(injured ~ position, family = binomial, data = pl), test = "Chisq")
inj.pos  <- update(inj.final, . ~ . + position)
inj.posL <- update(inj.final, . ~ . + position * training_load)
anova(inj.final, inj.pos, inj.posL, test = "Chisq")
# Is training load associated with position? Log-linear (Poisson) model on the table
tab <- as.data.frame(table(position = pl$position, load = factor(pl$training_load)))
ind <- glm(Freq ~ position + load, family = poisson, data = tab)
c(dev = deviance(ind), df = df.residual(ind), p = pchisq(deviance(ind), df.residual(ind), lower.tail = FALSE))
sum(fitted(ind) < 5)
tab$L <- as.numeric(tab$load)
trend <- glm(Freq ~ position + load + position:L, family = poisson, data = tab)
anova(ind, trend, test = "Chisq")

# 4 Results
summary(inj.final)
exp(cbind(OR = coef(inj.final), confint(inj.final)))["prev_injuries", ]
b <- coef(inj.final); V <- vcov(inj.final)
or_at <- function(main, int, at) {           # OR for 1-unit change in `main` at value `at` of the other variable
  g <- setNames(rep(0, length(b)), names(b)); g[main] <- 1; g[int] <- at
  est <- sum(g * b); se <- sqrt(drop(t(g) %*% V %*% g))
  round(exp(c(OR = est, lo = est - 1.96 * se, hi = est + 1.96 * se)), 3)
}
t(sapply(c(20, 25, 30, 35), function(a) or_at("training_load", "age:training_load", a)))   # load OR by age
t(sapply(1:5, function(L) or_at("age", "age:training_load", L)))                        # age OR by load
nd <- expand.grid(age = c(20, 25, 30, 35), training_load = c(2, 3, 4, 5), prev_injuries = 1)
nd$p <- round(predict(inj.final, newdata = nd, type = "response"), 3)
xtabs(p ~ age + training_load, nd)

# 5 Goodness of fit (binary data: deviance test not valid)
p <- fitted(inj.final); r <- pl$injured - p
bins <- cut(p, quantile(p, 0:20/20), include.lowest = TRUE)
pb <- tapply(p, bins, mean); rb <- tapply(r, bins, mean)
se <- 2 * sqrt(tapply(p * (1 - p), bins, sum)) / tapply(p, bins, length)
sum(abs(rb) > se)
plot(pb, rb, pch = 19, ylim = range(c(rb, se, -se)), xlab = "Mean fitted probability", ylab = "Mean residual",
     main = "Binned residuals"); lines(pb, se, lty = 2); lines(pb, -se, lty = 2); abline(h = 0)
dec <- cut(p, quantile(p, 0:10/10), include.lowest = TRUE)
cbind(obs = tapply(pl$injured, dec, sum), exp = round(tapply(p, dec, sum), 1))
hl_test <- function(fit, g = 10) {           # Hosmer-Lemeshow test with g groups
  p <- fitted(fit); d <- cut(p, quantile(p, 0:g/g), include.lowest = TRUE)
  o <- tapply(fit$y, d, sum); e <- tapply(p, d, sum); n <- tapply(p, d, length)
  h <- sum((o - e)^2 / (e * (1 - e / n)))
  c(HL = h, df = g - 2, p = pchisq(h, g - 2, lower.tail = FALSE))
}
t(sapply(c(8, 10, 12), function(g) hl_test(inj.final, g)))
# Clustering by team: does adding team improve the fit?
anova(inj.final, update(inj.final, . ~ . + factor(team)), test = "Chisq")
cd <- cooks.distance(inj.final); sort(cd, decreasing = TRUE)[1:3]
max(hatvalues(inj.final)); 2 * length(b) / nrow(pl)
