#load the dataset
players <- read.csv("league_players.csv")

#inspect the variables
summary(players$age)
summary(players$minutes_played)
table(players$position)
table(players$training_load)

#create age groups
age_breaks <- unique(as.numeric(quantile(
  players$age,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)))

players$age_group <- cut(
  players$age,
  breaks = age_breaks,
  include.lowest = TRUE,
  labels = c("Younger", "Middle", "Older")[seq_len(length(unique(age_breaks))-1)]
)

#create playing time groups
minutes_breaks <- unique(as.numeric(quantile(
  players$minutes_played,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)))

players$playing_time <- cut(
  players$minutes_played,
  breaks = minutes_breaks,
  include.lowest = TRUE,
  labels = c("Low", "Medium", "High")[seq_len(length(unique(minutes_breaks))-1)]
)

#create training load groups
players$training_group <- factor(
  players$training_load,
  levels = 1:5,
  labels = c("Very low", "Low", "Medium", "High", "Very high")
)

#contingency table: position vs playing time
position_table <- table(
  players$position,
  players$playing_time
)

position_table
prop.table(position_table, margin = 1) * 100

#chi-squared test
position_test <- chisq.test(position_table)

position_test
position_test$expected
min(position_test$expected)

#contingency table: age group vs playing time
age_table <- table(
  players$age_group,
  players$playing_time
)

age_table
prop.table(age_table, margin = 1) * 100

#chi-squared test 
age_test <- chisq.test(age_table)

age_test
age_test$expected
min(age_test$expected)

#contingency table: training load vs playing time
training_table <- table(
  players$training_group,
  players$playing_time
)

training_table
prop.table(training_table, margin = 1) * 100

#chi-squared teat
training_test <- chisq.test(training_table)

training_test
training_test$expected
min(training_test$expected)

# Age groups
players$age_group_report <- cut(
  players$age,
  breaks = c(16, 24, 28, 37),
  labels = c("17-23", "24-27", "28-36"),
  right = FALSE
)

# Playing-time groups
players$playing_time_report <- cut(
  players$minutes_played,
  breaks = c(-Inf, 2240, 2850, Inf),
  labels = c("Low", "Medium", "High"),
  right = FALSE
)

# Position categories
players$position <- factor(
  players$position,
  levels = c("DEF", "GK", "MID", "FWD")
)

# Check group sizes
table(players$age_group_report)
table(players$playing_time_report)
table(players$position)

# Three-way contingency table
q3_threeway_table <- xtabs(
  ~ position + age_group_report + playing_time_report,
  data = players
)

q3_threeway_data <- as.data.frame(q3_threeway_table)

# Full model
q3_full_model <- glm(
  Freq ~ position * age_group_report * playing_time_report,
  family = poisson,
  data = q3_threeway_data
)

summary(q3_full_model)

# Remove three-way interaction
q3_no_threeway <- update(
  q3_full_model,
  . ~ . - position:age_group_report:playing_time_report
)

anova(q3_no_threeway, q3_full_model, test = "Chisq")

# Remove position x age interaction
q3_no_position_age <- update(
  q3_no_threeway,
  . ~ . - position:age_group_report
)

anova(q3_no_position_age, q3_no_threeway, test = "Chisq")

# Remove age x playing-time interaction
q3_final_model <- update(
  q3_no_position_age,
  . ~ . - age_group_report:playing_time_report
)

anova(q3_final_model, q3_no_position_age, test = "Chisq")

# Final model
summary(q3_final_model)

# Goodness of fit
q3_deviance <- deviance(q3_final_model)
q3_df <- df.residual(q3_final_model)
q3_gof_p <- pchisq(q3_deviance, q3_df, lower.tail = FALSE)

q3_deviance
q3_df
q3_gof_p

# AIC
AIC(q3_final_model)

# Observed and fitted frequencies
q3_results <- data.frame(
  Observed = q3_threeway_data$Freq,
  Fitted = fitted(q3_final_model)
)

head(q3_results)




