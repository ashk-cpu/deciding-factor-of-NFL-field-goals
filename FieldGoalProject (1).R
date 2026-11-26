# Loading data
data <- read.csv("play_by_play_2025.csv")

# Singling out field goal plays
field_goal_data <- data[data$play_type == "field_goal",]

# Inspecting data
str(field_goal_data)
head(field_goal_data)

# Keeping only needed columns such as kick_distance, field_goal_result, etc.
keep_cols <- c("kicker_player_name", "game_stadium", "weather","kick_distance", "home_team", "posteam", "field_goal_result", "game_seconds_remaining", "score_differential", "posteam_score", "defteam_score", "fg_prob", "temp", "wind", "roof")
fg_data <- field_goal_data[,keep_cols]

# Assigning factors to field_goal_result column such that 1 = made and 2 = missed
fg_data$field_goal_result <- ifelse((fg_data$field_goal_result == "made"),
                  1,
                  2
                  )

# Creating a new column called relative_distance where 3 = long distance, 2 = medium distance, and 1 = short distance
fg_data$relative_distance <- ifelse((fg_data$kick_distance > 49),
                                    3,
                                    ifelse((fg_data$kick_distance > 29 & fg_data$kick_distance < 50),
                                           2,
                                           1
                                           )
                                    )

# Creating a new column titled high_pressure where 1 = high pressure and 2 = low pressure
fg_data$high_pressure <- ifelse((fg_data$game_seconds_remaining < 120 & 
                                   fg_data$score_differential < 0 & 
                                   fg_data$score_differential > -4), 1, 2)


# Creating a vector where each team is only featured once
unique_teams <- unique(fg_data$posteam)

# Creating a function to graph a team's field goal results overall as well as their long distance results
grapher <- function(teamcode) {
  team_plays <- fg_data[fg_data$posteam == teamcode,]
  team_result_count <- table(team_plays$field_goal_result)
  rownames(team_result_count) <- c("Made", "Missed")
  barplot(team_result_count,
          main = paste(teamcode, "field goal results"),
          xlab = "Field goal results",
          ylab = "Count",
          col = c("darkgreen","red3"))
  ld_team_plays <- team_plays[team_plays$relative_distance == 3,]
  ld_team_result_count <- table(ld_team_plays$field_goal_result)
  rownames(ld_team_result_count) <- c("Made", "Missed")
  barplot(ld_team_result_count,
          main = paste(teamcode, "long distance field goal results"),
          xlab = "Field goal results",
          ylab = "Count",
          col = c("darkgreen","red3"))
}

# Looping that function for all 32 teams
# for(teams in unique_teams) {
  # grapher(teams)
# }

# Putting this all on one bar plot
team_v_result_table <- table(fg_data$field_goal_result, fg_data$posteam)
team_v_result_percent_table <- prop.table(team_v_result_table, margin = 2) * 100
rownames(team_v_result_percent_table) <- c("Made", "Missed")

# Graphing that table above
barplot(team_v_result_percent_table,
        beside = FALSE,
        las = 2,
        main = "Field goal results based on teams",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Finding the most accurate team
highest_accuracy_by_team <- 0
for (team in unique_teams) {
  team_data <- fg_data[fg_data$posteam == team,]
  team_results <- team_data[team_data$field_goal_result == 1,]
  team_prob <- (nrow(team_results))/(nrow(team_data))
  if (team_prob > highest_accuracy_by_team) {
    highest_accuracy_by_team <- team_prob
    most_accurate_team <- team
  } else if (team_prob == highest_accuracy_by_team) {
    most_accurate_team <- c(team, most_accurate_team)
  }
}

# Finding the least accurate team
lowest_accuracy_by_team <- 1
for (team in unique_teams) {
  team_data <- fg_data[fg_data$posteam == team,]
  team_results <- team_data[team_data$field_goal_result == 1,]
  team_prob <- (nrow(team_results))/(nrow(team_data))
  if (team_prob < lowest_accuracy_by_team) {
    lowest_accuracy_by_team <- team_prob
    least_accurate_team <- team
  } else if (team_prob == lowest_accuracy_by_team) {
    least_accurate_team <- c(team, least_accurate_team)
  }
}

# Creating a table displaying relative distances vs. results
distance_v_result_table <- table(fg_data$field_goal_result, fg_data$relative_distance)
distance_v_result_percent_table <- prop.table(distance_v_result_table, margin = 2) * 100
colnames(distance_v_result_percent_table) <- c("Short", "Medium", "Long")
rownames(distance_v_result_percent_table) <- c("Made", "Missed")

# Graphing that table
barplot(distance_v_result_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results across distances",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Doing the same for high pressure plays
high_pressure_plays <- fg_data[fg_data$high_pressure == 1,]
distance_v_result_given_high_pressure_table <- table(high_pressure_plays$field_goal_result, high_pressure_plays$relative_distance)
distance_v_result_given_high_pressure_percent_table <- prop.table(distance_v_result_given_high_pressure_table, margin = 2) * 100
rownames(distance_v_result_given_high_pressure_percent_table) <- c("Made", "Missed")
colnames(distance_v_result_given_high_pressure_percent_table) <- c("Short", "Medium", "Long")

# Graphing that table above
barplot(distance_v_result_given_high_pressure_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "High pressure field goal results across distances",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Making a histogram of kick distances
hist(fg_data$kick_distance, main = "Kick Distance Spread",
     xlab = "Distance", ylab = "Count", col = "lightblue", xlim = c(10,70), ylim = c(0,200))

# Placing a line to symbolize the mean
abline(v = mean(fg_data$kick_distance), lwd = 3, lty = 2, col = "red3")

# Altering the roof column so that 1 = indoors and 2 = outdoors
fg_data$roof <- ifelse((fg_data$roof == "outdoors"), 2, 1)

# Creating a table displaying roof vs. result
roof_v_result_table <- table(fg_data$field_goal_result, fg_data$roof)
roof_v_result_percent_table <- prop.table(roof_v_result_table, margin = 2) *100
rownames(roof_v_result_percent_table) <- c("Made", "Missed")
colnames(roof_v_result_percent_table) <- c("Indoors", "Outdoors")

# Graphing that table
barplot(roof_v_result_percent_table,
        legend.text = TRUE,
        main = "Field goal results across stadium types",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))


# Creating a table displaying pressure v. results
pressure_v_result_table <- table(fg_data$field_goal_result, fg_data$high_pressure)
pressure_v_result_percent_table <- prop.table(pressure_v_result_table, margin = 2) * 100
rownames(pressure_v_result_percent_table) <- c("Made", "Missed")
colnames(pressure_v_result_percent_table) <- c("High pressure", "Low pressure")

# Graphing that table
barplot(pressure_v_result_percent_table,
        legend.text = TRUE,
        main = "Field goal results vs. pressure",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Getting unique kickers
unique_kickers <- unique(fg_data$kicker_player_name)

# Finding the most accurate kicker
highest_accuracy <- 0
for (kicker in unique_kickers) {
  kicker_data <- fg_data[fg_data$kicker_player_name == kicker,]
  if (nrow(kicker_data) < 20) {
    next
  } 
  kicker_results <- kicker_data[kicker_data$field_goal_result == 1,]
  kicker_prob <- (nrow(kicker_results))/(nrow(kicker_data))
  if (kicker_prob > highest_accuracy) {
    highest_accuracy <- kicker_prob
    most_accurate <- kicker
  } else if (kicker_prob == highest_accuracy) {
    most_accurate <- c(kicker, most_accurate)
  }
}

# Finding the least accurate kicker
lowest_accuracy <- 1
for (kicker in unique_kickers) {
  kicker_data <- fg_data[fg_data$kicker_player_name == kicker,]
  if (nrow(kicker_data) < 20) {
    next
  } 
  kicker_results <- kicker_data[kicker_data$field_goal_result == 1,]
  kicker_prob <- (nrow(kicker_results))/(nrow(kicker_data))
  if (kicker_prob < lowest_accuracy) {
    lowest_accuracy <- kicker_prob
    least_accurate <- kicker
  } else if (kicker_prob == lowest_accuracy) {
    least_accurate <- c(kicker, least_accurate)
  }
}

# Putting all the kickers on one plot
# First we need to single out kickers who had more than 20 attempts
qualified_kickers <- ""
for (kicker in unique_kickers) {
  kicker_data <- fg_data[fg_data$kicker_player_name == kicker,]
  if (nrow(kicker_data) < 20)
    next
  qualified_kickers <- c(qualified_kickers, kicker)
}
qualified_kicker_plays <- fg_data[fg_data$kicker_player_name %in% qualified_kickers,]
kicker_v_result_table <- table(qualified_kicker_plays$field_goal_result, qualified_kicker_plays$kicker_player_name)
kicker_v_result_percent_table <- prop.table(kicker_v_result_table, margin = 2) * 100
rownames(kicker_v_result_percent_table) <- c("Made", "Missed")
barplot(kicker_v_result_percent_table,
        beside = FALSE,
        las = 2,
        main = "Field goal results based on kickers",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Graphing distance vs. result on a boxplot
boxplot(fg_data$kick_distance~fg_data$field_goal_result,
        main = "Kick distance vs. Field Goal Result",
        ylab = "Distance",
        xlab = "Result (1=made), (2=missed)",
        col = c("darkgreen", "red3"))

# Graphing temperature vs. result on a boxplot
boxplot(fg_data$temp~fg_data$field_goal_result,
        main = "Temperature vs. Field Goal Result",
        xlab = "Result (1=made), (2=missed)",
        ylab = "Temp",
        col = c("darkgreen", "red3"))

#Graphing wind vs. result on a boxplot
boxplot(fg_data$wind~fg_data$field_goal_result,
        main = "Wind vs. Field Goal Result",
        xlab = "Result (1=made), (2=missed)",
        ylab = "Wind",
        col = c("darkgreen", "red3"))

#filtering weather into different categories making it easier for R to detect 
fg_data$relative_weather <- ifelse(fg_data$roof == 1, "Indoors", 
                                   ifelse(grepl("sunny|clear|fair|overcast", fg_data$weather, ignore.case = TRUE), "Sunny",
                                          ifelse(grepl("cloudy",fg_data$weather, ignore.case = TRUE), "Cloudy",
                                                 ifelse(grepl("Snow|Wintry", fg_data$weather, ignore.case = TRUE), "Snow",
                                                        ifelse(grepl("Rain", fg_data$weather, ignore.case = TRUE), "Rain",
                                                               "Unknown"
                                                        )
                                                 )
                                          )
                                   )
                           )
# Creating a table displaying relative weather vs. results
weather_v_result_table <- table(fg_data$field_goal_result, fg_data$relative_weather)
weather_v_result_percent_table <- prop.table(weather_v_result_table, margin = 2) * 100
rownames(weather_v_result_percent_table) <- c("Made", "Missed")

# Graphing that table
barplot(weather_v_result_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results across different weather",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Creating a new column called rain or not
fg_data$rain_or_not <- ifelse((fg_data$relative_weather == "Rain"), 1, 0) 

# Creating a table displaying rain vs. results
rain_v_result_table <- table(fg_data$field_goal_result, fg_data$rain_or_not)
rain_v_result_percent_table <- prop.table(rain_v_result_table, margin = 2) * 100
rownames(rain_v_result_percent_table) <- c("Made", "Missed")
colnames(rain_v_result_percent_table) <- c("No rain", "Rain")

# Graphing that table above
barplot(rain_v_result_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results with existence of rain",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Filtering based off of stadiums
unique_stadiums <- unique(fg_data$game_stadium)

# Creating a function to graph the stadium data
grapher2 <- function(stadium) {
  stadium_plays <- fg_data[fg_data$game_stadium == stadium,]
  stadium_result_count <- table(stadium_plays$field_goal_result)
  rownames(stadium_result_count) <- c("Made", "Missed")
  barplot(stadium_result_count,
          main = paste(stadium, "field goal results"),
          xlab = "Field goal results",
          ylab = "Count",
          col = c("darkgreen","red3"))
}

# Looping that function for all stadiums
# for(stadiums in unique_stadiums) {
  # grapher2(stadiums)
# }

# Putting this all on one bar plot
stadium_v_result_table <- table(fg_data$field_goal_result, fg_data$game_stadium)
stadium_v_result_percent_table <- prop.table(stadium_v_result_table, margin = 2) * 100
rownames(stadium_v_result_percent_table) <- c("Made", "Missed")

# Graphing that table above
barplot(stadium_v_result_percent_table,
        beside = FALSE,
        las = 2,
        main = "Field goal results based on stadiums",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Finding the most accurate stadium
highest_accuracy_in_stadium <- 0
for (stadium in unique_stadiums) {
  stadium_data <- fg_data[fg_data$game_stadium == stadium,]
  stadium_results <- stadium_data[stadium_data$field_goal_result == 1,]
  stadium_prob <- (nrow(stadium_results))/(nrow(stadium_data))
  if (stadium_prob > highest_accuracy_in_stadium) {
    highest_accuracy_in_stadium <- stadium_prob
    most_accurate_stadium <- stadium
  } else if (stadium_prob == highest_accuracy_in_stadium) {
    most_accurate_stadium <- c(stadium, most_accurate_stadium)
  }
}

# Finding the least accurate stadium
lowest_accuracy_in_stadium <- 1
for (stadium in unique_stadiums) {
  stadium_data <- fg_data[fg_data$game_stadium == stadium,]
  stadium_results <- stadium_data[stadium_data$field_goal_result == 1,]
  stadium_prob <- (nrow(stadium_results))/(nrow(stadium_data))
  if (stadium_prob < lowest_accuracy_in_stadium) {
    lowest_accuracy_in_stadium <- stadium_prob
    least_accurate_stadium <- stadium
  } else if (stadium_prob == lowest_accuracy_in_stadium) {
    least_accurate_stadium<- c(stadium, least_accurate_stadium)
  }
}

# Creating a new column based on kicker's experience levels
kicker_info <- read.csv("Kickers.csv")
fg_data$experience <- kicker_info$experience[match(fg_data$kicker_player_name, kicker_info$kicker_name)]

# Creating a boxplot based off experience
boxplot(fg_data$experience~fg_data$field_goal_result,
        main = "Experience vs. Field Goal Result",
        xlab = "Result (1=made), (2=missed)",
        ylab = "Years of experience",
        col = c("darkgreen", "red3"))

# Separating rookies from everyone else
fg_data$rookie_or_not <- ifelse((fg_data$experience == 0), 1, 0)

# Creating a table of rookie vs. result
rookie_v_result_table <- table(fg_data$field_goal_result, fg_data$rookie_or_not)
rookie_v_result_percent_table <- prop.table(rookie_v_result_table, margin = 2) * 100
rownames(rookie_v_result_percent_table) <- c("Made", "Missed")
colnames(rookie_v_result_percent_table) <- c("Nonrookie", "Rookie")

# Graphing that table above
barplot(rookie_v_result_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results based on rookies",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Doing the same thing but for long distance plays
ld_plays <- fg_data[fg_data$relative_distance == 3,]
rookie_v_result_ld_table <- table(ld_plays$field_goal_result, ld_plays$rookie_or_not)
rookie_v_result_percent_ld_table <- prop.table(rookie_v_result_ld_table, margin = 2) * 100
rownames(rookie_v_result_percent_ld_table) <- c("Made", "Missed")
colnames(rookie_v_result_percent_ld_table) <- c("Nonrookie", "Rookie")

# Graphing that table above
barplot(rookie_v_result_percent_ld_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "Long distance field goal results based on rookies",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Doing the same thing for high pressure plays (we realized that the sample size is too small to make a meaningful observation)
high_pressure_plays <- fg_data[fg_data$high_pressure == 1,]
rookie_v_result_given_high_pressure_table <- table(high_pressure_plays$field_goal_result, high_pressure_plays$rookie_or_not)
rookie_v_result_given_high_pressure_percent_table <- prop.table(rookie_v_result_given_high_pressure_table, margin = 2) * 100
rownames(rookie_v_result_given_high_pressure_percent_table) <- c("Made", "Missed")
colnames(rookie_v_result_given_high_pressure_percent_table) <- c("Nonrookie", "Rookie")

# Graphing that table above
barplot(rookie_v_result_given_high_pressure_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "High pressure field goal results based on rookies",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Making a new column named home_or_not
fg_data$home_or_not <- ifelse((fg_data$posteam == fg_data$home_team), 1, 0)

# Creating a table of home or not vs. result
home_v_result_table <- table(fg_data$field_goal_result, fg_data$home_or_not)
home_v_result_percent_table <- prop.table(home_v_result_table, margin = 2) *100
rownames(home_v_result_percent_table) <- c("Made", "Missed")
colnames(home_v_result_percent_table) <- c("Away", "Home")

# Graphing that table
barplot(home_v_result_percent_table,
        legend.text = TRUE,
        main = "Field goal results vs. home/away",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Doing the same for high pressure plays
high_pressure_plays <- fg_data[fg_data$high_pressure == 1,]
home_v_result_given_high_pressure_table <- table(high_pressure_plays$field_goal_result, high_pressure_plays$home_or_not)
home_v_result_given_high_pressure_percent_table <- prop.table(home_v_result_given_high_pressure_table, margin = 2) * 100
rownames(home_v_result_given_high_pressure_percent_table) <- c("Made", "Missed")
colnames(home_v_result_given_high_pressure_percent_table) <- c("Away", "Home")

# Graphing that table above
barplot(home_v_result_given_high_pressure_percent_table,
        beside = FALSE,
        legend.text = TRUE,
        main = "High pressure field goal results vs. home/away",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Making a boxplot based off fg_prob
boxplot(fg_data$fg_prob~fg_data$field_goal_result,
        main = "Field Goal Probability vs. Field Goal Result",
        xlab = "Result (1=made), (2=missed)",
        ylab = "Probability",
        col = c("darkgreen", "red3"))

# Making a high pressure results given long distance barplot
hp_results_given_ld <- table(ld_plays$field_goal_result, ld_plays$high_pressure)
hp_results_given_ld_percent <- prop.table(hp_results_given_ld, margin = 2) * 100
rownames(hp_results_given_ld_percent) <- c("Made", "Missed")
colnames(hp_results_given_ld_percent) <- c("High Pressure", "Low Pressure")

# Graphing that table above
barplot(hp_results_given_ld_percent,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results vs. pressure given long distance",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Chi-squared test for rookies (can't reject H0)
chisq_rookie_table <- table(fg_data$field_goal_result, fg_data$rookie_or_not)
rookie_chisq_results <- chisq.test(chisq_rookie_table)

#Chi-squared test for home team (can't reject H0)
chisq_home_table <- table(fg_data$field_goal_result, fg_data$home_or_not)
home_chisq_results <- chisq.test(chisq_home_table)

# Chi-squared test for rain (can't reject H0, almost statistically significant)
chisq_rain_table <- table(fg_data$field_goal_result, fg_data$rain_or_not)
rain_chisq_results <- chisq.test(chisq_rain_table)

#Chi-squared test for roof (can't reject H0)
chisq_roof_table <- table(fg_data$field_goal_result, fg_data$roof)
roof_chisq_results <- chisq.test(chisq_roof_table)

#Chi-squared test for pressure (can't reject H0)
chisq_pressure_table <- table(fg_data$field_goal_result, fg_data$high_pressure)
pressure_chisq_results <- chisq.test(chisq_pressure_table)

# Chi-squared test for relative distance (reject H0 in favor of HA)
chisq_distance_table <- table(fg_data$field_goal_result, fg_data$relative_distance)
distance_chisq_results <- chisq.test(chisq_distance_table)

# Chi-squared test for kickers (can't reject H0)
chisq_kicker_test <- table(qualified_kicker_plays$field_goal_result, qualified_kicker_plays$kicker_player_name)
kicker_chisq_results <- chisq.test(chisq_kicker_test)

# Two sample t test for temperature (can't reject H0)
t_test_temp <- t.test(fg_data$temp ~ fg_data$field_goal_result)

# Two sample t test for wind (can't reject H0)
t_test_wind <- t.test(fg_data$wind ~ fg_data$field_goal_result)

# Two sample t test for experience (can't reject H0)
t_test_experience <- t.test(fg_data$experience ~ fg_data$field_goal_result)

# Two sample t test for kick distance (reject H0 in favor of HA)
t_test_distance <- t.test(fg_data$kick_distance ~ fg_data$field_goal_result)

# Conclusion from tests
# Rain and kick_distance are the two greatest factors determining field goal results

# Now let's see how the presence of rain effects the extent to which distance effects results
rain_plays <- fg_data[fg_data$rain_or_not == 1,]

# Making a relative distance vs. results given rain table
distance_v_results_given_rain <- table(rain_plays$field_goal_result, rain_plays$relative_distance)
distance_v_results_given_rain_percent <- prop.table(distance_v_results_given_rain, margin = 2) * 100
rownames(distance_v_results_given_rain_percent) <- c("Made", "Missed")
colnames(distance_v_results_given_rain_percent) <- c("Short", "Medium", "Long")

# Graphing that table above
barplot(distance_v_results_given_rain_percent,
        beside = FALSE,
        legend.text = TRUE,
        main = "Field goal results across distances given rain",
        xlab = "Results",
        ylab = "Percentage",
        col = c("darkgreen", "red3"))

# Showing this on a boxplot
boxplot(rain_plays$kick_distance~rain_plays$field_goal_result,
        main = "Distance v. results given rain",
        xlab = "Result (1=made), (2=missed)",
        ylab = "Distance (yards)",
        col = c("darkgreen", "red3"))

# Doing a two sample t test to validate these results
t_test_distance_rain <- t.test(fg_data$kick_distance ~ fg_data$field_goal_result)

# Recoding the field goal result factors for the next steps
fg_data$field_goal_result <- ifelse((fg_data$field_goal_result == 1), 1, 0)

# Plotting results vs. distance scatter plot
plot(fg_data$field_goal_result~fg_data$kick_distance, 
     pch = 19, 
     xlim = c(0,70),
     ylim = c(0, 1),
     xlab = "Kick distance (yards)",
     ylab = "Field Goal Probability =",
     col = ifelse((fg_data$field_goal_result == 1), "darkgreen", "red3"))

# Making a linear regression model
simple_model <- lm(field_goal_result~kick_distance, data = fg_data)
summary(simple_model)

# Putting that line on the plot
abline(simple_model, col = "navy", lty = 2, lwd = 4)

# Making a more complicated model that takes into account rain
rain_model <- lm(field_goal_result~kick_distance + factor(rain_or_not),data = fg_data)
summary(rain_model)

# Now making an interaction model
interaction_model <- lm(field_goal_result~kick_distance * factor(rain_or_not), data = fg_data)
summary(interaction_model)

# Making predictions with the model
# First making a new data frame called test data without field goal results
test_data <- data.frame(kick_distance = c(20:70))

# Now making predictions
test_data_predictions <- predict(simple_model, newdata = test_data, interval = "confidence")

# Plotting the fg_prob column against distance
plot(fg_data$fg_prob~fg_data$kick_distance,
     xlab = "Kick distance",
     ylab = "Predicted probability",
     pch = 19,
     col = adjustcolor(ifelse((fg_data$field_goal_result == 1), "darkgreen", "red3"), alpha = 0.3),
     xlim = c(20,70),
     ylim = c(0,1),
     main = "NFL predictions vs. our predictions")

# Adding lines symbolizing the greatest and least possible probability
abline(h = 0, col = "red3", lty = 2, lwd = 2)
abline(h = 1, col = "darkgreen", lty = 2, lwd = 2)

# Adding regression line        
abline(simple_model, col = "black", lty = 2, lwd = 3)

# Simulating regression line that data collectors used to make probability guesses
simulated_model <- lm(fg_data$fg_prob~fg_data$kick_distance)
summary(simulated_model)

# Adding that regression line as well to compare it to ours
# abline(simulated_model, col = "purple2", lty = 2, lwd = 3)

# Log stuff
fg_data$log_kick_distance <- log(fg_data$kick_distance)
log_model <- lm(field_goal_result ~ log_kick_distance, data = fg_data)
log_data <- data.frame(log_kick_distance = log(c(10:70)))
log_data_predictions <- predict(log_model, newdata =  log_data, interval = "confidence")

# Plotting predictions
plot(c(10:70), log_data_predictions[, 1], 
     ylim = c(0,1), 
     ylab = "Predictions", 
     xlab = "Kick Distance", 
     main = "Log model Predictions",
     col = "navy",
     pch = 19)

# Adding lines at 1 and 0
abline(h = 0, col = "red3", lty = 2, lwd = 2)
abline(h = 1, col = "darkgreen", lty = 2, lwd = 2)

# Adding NFL predictions
points(fg_data$fg_prob~fg_data$kick_distance,
       col = adjustcolor(ifelse((fg_data$field_goal_result == 1), "darkgreen", "red3"), alpha = 0.3),
       pch = 19)

# Creating "useful" data frame for project
useful_data_cols <- c("field_goal_result", "kick_distance", "relative_distance", "high_pressure", "roof", "rain_or_not", "home_or_not", "experience", "rookie_or_not", "relative_weather", "temp", "wind")
useful_data <- fg_data[,useful_data_cols]


