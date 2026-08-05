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

# Creating a new column titled high_pressure where 1 = high pressure and 2 = low pressure
fg_data$high_pressure <- ifelse((fg_data$game_seconds_remaining < 60 & fg_data$score_differential < 0 & fg_data$score_differential > -4), 1, 2)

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

# Doing the same thing for high pressure plays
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