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

