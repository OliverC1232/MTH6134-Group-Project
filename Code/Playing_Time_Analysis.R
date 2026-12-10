# Load the player dataset
players <- read.csv("league_players.csv")

dim(players)
str(players)
summary(players)

# Check for missing values
colSums(is.na(players))

# Summarise minutes played by position
aggregate(
  minutes_played ~ position,
  data = players,
  FUN = function(x) c(
    Mean = mean(x),
    Median = median(x),
    SD = sd(x),
    Min = min(x),
    Max = max(x)
  )
)

# Calculate the correlation between age and minutes
cor(players$age, players$minutes_played)

# Identify players with max playing time
sum(players$minutes_played == 3960)

table(players$position[players$minutes_played == 3960])

# Plot minutes played by position
boxplot(
  minutes_played ~ position,
  data = players,
  main = "Minutes Played by Position",
  xlab = "Position",
  ylab = "Minutes Played"
)

# Plot age against minutes played
plot(
  players$age,
  players$minutes_played,
  main = "Age vs Minutes Played",
  xlab = "Age",
  ylab = "Minutes Played",
  pch = 19
)

# Model 1 - Age and position
model1 <- lm(
  minutes_played ~ age + position,
  data = players
)

summary(model1)

# Model 2 - Include an age-position interaction
model2 <- lm(
  minutes_played ~ age * position,
  data = players
)

summary(model2)

# Compare the 2 models
anova(model1, model2)

# Check the regression assumptions
par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))

# Calculate cook's distance
n <- nobs(model1)
p <- length(coef(model1))

cooks <- cooks.distance(model1)

max(cooks)
which(cooks > 4/n)
sum(cooks > 4/n)

# Identify unusually large residuals
student_res <- rstudent(model1)

which(abs(student_res) > 3)
sum(abs(student_res) > 3)

# Check leverage values
leverage <- hatvalues(model1)

max(leverage)
which(leverage > 2*p/n)
sum(leverage > 2*p/n)

# Refit model without observation 43
model1_sensitivity <- lm(
  minutes_played ~ age + position,
  data = players[-43, ]
)

summary(model1)
summary(model1_sensitivity)

coef(model1)
coef(model1_sensitivity)

summary(model1)$r.squared
summary(model1_sensitivity)$r.squared

# Identify players with max recorded minutes
max_players <- players[players$minutes_played == 3960, ]

table(max_players$position)

summary(max_players$age)

# Compare average playing time
mean(players$minutes_played)

mean(players$minutes_played[
  players$minutes_played < 3960
])

# Refit model excluding maximum-minute players
model_ceiling <- lm(
  minutes_played ~ age + position,
  data = players[players$minutes_played < 3960, ]
)

# Compare coefficients and model fit
coef(model1)
coef(model_ceiling)

summary(model1)$r.squared
summary(model_ceiling)$r.squared

# Examine the revised model
summary(model_ceiling)

confint(model1)

model3 <- lm(
  minutes_played ~ age + position + training_load,
  data = players
)

summary(model3)
anova(model1, model3)
AIC(model1, model3)

# Test whether age interacts with position
model4 <- lm(
  minutes_played ~ age * position + training_load,
  data = players
)

anova(model3, model4)

confint(model3)

# Regression diagnostics plots
par(mfrow = c(2, 2))
plot(model3)
par(mfrow = c(1, 1))


# Check influential observations
max(cooks.distance(model3))
sum(cooks.distance(model3) > 4/nobs(model3))

# Exclude unusual observation 43
model3_sensitivity <- lm(
  minutes_played ~ age + position + training_load,
  data = players[-43, ]
)

# Exclude players with 3960 recorded minutes
model3_ceiling <- lm(
  minutes_played ~ age + position + training_load,
  data = players[players$minutes_played < 3960, ]
)

# Compare coefficients
coef(model3)
coef(model3_sensitivity)
coef(model3_ceiling)

# Compare model fit
summary(model3)$r.squared
summary(model3_sensitivity)$r.squared
summary(model3_ceiling)$r.squared


#### Figure: Predicted minutes played by training load and position ####

# Create prediction dataset
prediction_data <- expand.grid(
  training_load = 1:5,
  position = model3$xlevels$position,
  age = mean(players$age)
)

prediction_data$position <- factor(
  prediction_data$position,
  levels = model3$xlevels$position
) 

# Calculate predictions and standard errors
predictions <- predict(
  model3,
  newdata = prediction_data,
  se.fit = TRUE
)

# Calculate 95% confidence intervals
prediction_data$fit <- predictions$fit

prediction_data$lower <- predictions$fit -
  qt(0.975, df.residual(model3)) * predictions$se.fit

prediction_data$upper <- predictions$fit +
  qt(0.975, df.residual(model3)) * predictions$se.fit

# Order positions
positions <- model3$xlevels$position

# Export graph as PDF
pdf("fig3_regression_predictions.pdf", width = 7, height = 5)

# Set up graph
plot(
  NA,
  xlim = c(1, 5),
  ylim = range(prediction_data$lower, prediction_data$upper),
  xlab = "Training load (1 = low, 5 = high)",
  ylab = "Predicted minutes played",
  main = "Predicted Playing Time by Training Load and Position"
)

# Add confidence intervals and regression lines
for (i in seq_along(positions)) {
  
  d <- prediction_data[prediction_data$position == positions[i], ]
  d <- d[order(d$training_load), ]
  
  polygon(
    c(d$training_load, rev(d$training_load)),
    c(d$lower, rev(d$upper)),
    col = adjustcolor(i, alpha.f = 0.12),
    border = NA
  )
  
  lines(
    d$training_load,
    d$fit,
    type = "b",
    pch = 16,
    lty = i,
    col = i
  )
}

# Add legend
legend(
  "topleft",
  legend = positions,
  col = seq_along(positions),
  lty = seq_along(positions),
  pch = 16,
  title = "Position"
)

dev.off()




