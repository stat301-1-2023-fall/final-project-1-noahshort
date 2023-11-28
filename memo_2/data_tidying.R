library(tidyverse)
position_levels = c("QB", "RB", "WR", "TE", "FB", "P", "K", "S", "OG", "LB", "CB", "OT", "DT", "C")
raw_passing_19 <- read_csv("data/rotowire-passing-fantasy-stats-19.csv")
raw_passing_20 <- read_csv("data/rotowire-passing-fantasy-stats-20.csv")
raw_passing_21 <- read_csv("data/rotowire-passing-fantasy-stats-21.csv")
raw_passing_22 <- read_csv("data/rotowire-passing-fantasy-stats-22.csv")

raw_rushing_19 <- read_csv("data/rotowire-rushing-fantasy-stats-19.csv")
raw_rushing_20 <- read_csv("data/rotowire-rushing-fantasy-stats-20.csv")
raw_rushing_21 <- read_csv("data/rotowire-rushing-fantasy-stats-21.csv")
raw_rushing_22 <- read_csv("data/rotowire-rushing-fantasy-stats-22.csv")

raw_receiving_19 <- read_csv("data/rotowire-receiving-fantasy-stats-19.csv")
raw_receiving_20 <- read_csv("data/rotowire-receiving-fantasy-stats-20.csv")
raw_receiving_21<- read_csv("data/rotowire-receiving-fantasy-stats-21.csv")
raw_receiving_22 <- read_csv("data/rotowire-receiving-fantasy-stats-22.csv")

workout_qb <- read_csv("data/workout-stats-QB.csv")
workout_rb <- read_csv("data/workout-stats-RB.csv")
workout_wr <- read_csv("data/workout-stats-WR.csv")
workout_te <- read_csv("data/workout-stats-TE.csv")

#Following lines of code were done after an initial test of the code
#function added later
sets <- list(passing_19, passing_20, passing_21, passing_22, rushing_19, rushing_20, rushing_21, rushing_22, receiving_19, receiving_20, receiving_21, receiving_22)

#Checking duplicates - there are 2 Josh Johnsons in Pass 21
passing_21 |> 
  count(name) |> 
  filter(n > 1)
#Can amend this by grouping by name and summing all numeric columns

unique_passing_22 <- passing_22 |> 
  group_by(name) |> 
  summarize(across(.cols = everything(),
                   .fns = ~ if (is.numeric(.)) sum(.) else first(.),
                   .names = "{.col}"))
unique_passing_22 |> filter(name == "Baker Mayfield")
#Add this to the cleanup function

naming_numerizing <- function(df){
  df |> 
    filter(...1 != "Name") |> 
    rename(
      name = ...1,
      team = ...2,
      position = ...3,
      games_played = ...4,
      fantasy_points = Fantasy,
      pass_completions = Passing,
      pass_attempts = ...7,
      pass_yards = ...8,
      pass_touchdowns = ...9,
      interceptions = ...10,
      rush_attempts = Rushing,
      rush_yards = ...12,
      rush_touchdowns = ...13,
      targets = ...15,
      receptions = Receiving,
      receiving_yards = ...16,
      receiving_touchdowns = ...17,
      total_fumbles = Fumbles,
      fumbles_lost = ...19
    ) |> 
    mutate(
      position = fct(position, position_levels),
      games_played = as.numeric(games_played),
      fantasy_points = as.numeric(fantasy_points),
      pass_completions = as.numeric(pass_completions),
      pass_attempts = as.numeric(pass_attempts),
      pass_yards = as.numeric(pass_yards),
      pass_touchdowns = as.numeric(pass_touchdowns),
      interceptions = as.numeric(interceptions),
      rush_attempts = as.numeric(rush_attempts),
      rush_yards = as.numeric(rush_yards),
      rush_touchdowns = as.numeric(rush_touchdowns),
      targets = as.numeric(targets),
      receptions = as.numeric(receptions),
      receiving_yards = as.numeric(receiving_yards),
      receiving_touchdowns = as.numeric(receiving_touchdowns),
      total_fumbles = as.numeric(total_fumbles),
      fumbles_lost = as.numeric(fumbles_lost)
    ) |> 
    group_by(name) |> 
    summarize(across(.cols = everything(),
                     .fns = ~ if (is.numeric(.)) sum(.) else first(.),
                     .names = "{.col}"))}

passing_19 <- naming_numerizing(raw_passing_19)
passing_20 <- naming_numerizing(raw_passing_20)
passing_21 <- naming_numerizing(raw_passing_21)
passing_22 <- naming_numerizing(raw_passing_22)

rushing_19 <- naming_numerizing(raw_rushing_19)
rushing_20 <- naming_numerizing(raw_rushing_20)
rushing_21 <- naming_numerizing(raw_rushing_21)
rushing_22 <- naming_numerizing(raw_rushing_22)

receiving_19 <- naming_numerizing(raw_receiving_19)
receiving_20 <- naming_numerizing(raw_receiving_20)
receiving_21 <- naming_numerizing(raw_receiving_21)
receiving_22 <- naming_numerizing(raw_receiving_22)

#The ideal next step is to combine all of these data sets using the key of
#a player's name, then sum up every stat and get per game metrics.
#Then we can filter by a certain number of games played, and later connect to 
#the workout data to look for correlations there 


x2_stats_2019 <- bind_rows(passing_19, rushing_19, receiving_19)
x2_stats_2020 <- bind_rows(passing_20, rushing_20, receiving_20)
x2_stats_2021 <- bind_rows(passing_21, rushing_21, receiving_21)
x2_stats_2022 <- bind_rows(passing_22, rushing_22, receiving_22)


#Interesting mix up here. We see that the rows for individual players do not match up
#When players appear on multiple stat data sets, the numbers are different. 
#After looking at the source data, I can tell that this is explained by the fact that
#a player's stats only show on each set for the games they recorded a stat in that 
#category. So, if a wide receiver only recorded a rushing statistic in 3 games, then 
#their data on that sheet only shows for those 3 games. 
#This is resolved by only keeping the row with the greatest games played, as it will 
#We can use slice head

stats_2019 <- x2_stats_2019 |> 
  arrange(name, desc(games_played)) |> 
  group_by(name) |> 
  slice_head()
stats_2019 |> arrange(desc(fantasy_points))  
#Boom, now repeat for 2020, 2021, 2022
stats_2020 <- x2_stats_2020 |> 
  arrange(name, desc(games_played)) |> 
  group_by(name) |> 
  slice_head()
stats_2020 |> arrange(desc(fantasy_points))

stats_2021 <- x2_stats_2021 |> 
  arrange(name, desc(games_played)) |> 
  group_by(name) |> 
  slice_head()
stats_2021 |> arrange(desc(fantasy_points))

stats_2022 <- x2_stats_2022 |> 
  arrange(name, desc(games_played)) |> 
  group_by(name) |> 
  slice_head()
stats_2022 |> arrange(desc(fantasy_points))

#Next step is to combine the data for all of the years. Just need to use a join and sum

full_stats <- bind_rows(stats_2019 |> ungroup(), 
                        stats_2020 |> ungroup(), 
                        stats_2021 |> ungroup(), 
                        stats_2022 |> ungroup()) |> 
  mutate(across(!c(position, team, name), as.numeric)) |> 
  group_by(name) |> 
  summarize(
    across(
      c(position, team),
      first
    ),
    across(
      c(games_played, fantasy_points, pass_completions, pass_attempts, pass_yards, pass_touchdowns, interceptions, rush_attempts, rush_yards, rush_touchdowns, receptions, targets, receiving_yards, receiving_touchdowns, total_fumbles, fumbles_lost),
      sum,
      na.rm = TRUE
    )
    
  )

full_stats
write_csv(full_stats, "data/total_stats_19thru22.csv")

per_game_stats <- full_stats |> 
  mutate(across(
    c(fantasy_points, pass_completions, pass_attempts, pass_yards, pass_touchdowns, interceptions, rush_attempts, rush_yards, rush_touchdowns, receptions, targets, receiving_yards, receiving_touchdowns, total_fumbles, fumbles_lost),
    function(x) {x / games_played}
  ))
 
per_game_stats 
write_csv(per_game_stats, "data/per_game_stats_19thru22.csv")

#Alright!

workout_qb
glimpse(workout_qb)
workout_levels = c("Combine", "Pro Day")
workout_cleanup <- function(df) {
  df |> 
    filter(...1 != "Name") |> 
    rename(
      name = ...1,
      team = ...2, #add a variable for drafted/not based on if team is "FA"
      height = Measurements, #turn this into a numeric
      year = Evaluation,
      type = ...4,
      weight = ...6,
      arm = ...7,
      hand = ...8,
      forty_dash = `Time Drills`,
      forty_pct = ...10,
      shuttle = ...11,
      shuttle_pct = ...12,
      cone = ...13,
      cone_pct = ...14,
      vert = Jumps,
      vert_pct = ...16,
      broad = ...17,
      broad_pct = ...18,
      bench = ...19,
      bench_pct = ...20
    ) |> 
    mutate(
      year = as.numeric(year),
      type = fct(type, workout_levels),
      weight = as.numeric(weight),
      arm = as.numeric(arm),
      hand = as.numeric(hand),
      forty_dash = as.numeric(forty_dash),
      forty_pct = as.numeric(forty_pct), #make the dashes and blanks NA values
      shuttle = as.numeric(shuttle),
      shuttle_pct = as.numeric(shuttle_pct),
      cone = as.numeric(cone),
      cone_pct = as.numeric(cone_pct),
      vert = as.numeric(vert),
      vert_pct = as.numeric(vert_pct),
      broad = as.numeric(broad),
      broad_pct = as.numeric(broad_pct),
      bench = as.numeric(bench),
      bench_pct = as.numeric(bench_pct)
    )
}


clean_workout_qb <- workout_cleanup(workout_qb)
clean_workout_wr <- workout_cleanup(workout_wr)
clean_workout_te <- workout_cleanup(workout_te)
clean_workout_rb <- workout_cleanup(workout_rb)

#Now we want to attach these to the tidied statistical data and add all of these
#workout variables to the observations there.
#Can also look at relationships within the combine data about metrics and drafted/not

full_workout_data <- bind_rows(clean_workout_qb, clean_workout_wr, clean_workout_te, clean_workout_rb)

full_workout_data
write_csv(full_workout_data, "data/workout_data.csv")

#Now we can join the total and per game stats data to the workout data using name as a key
#Want to attach only those that are in the stats data from the workout data.
#Notice that there are two team columns, I want the one from combine data because 
#we can see who was drafted and what team drafted them, compared to a random team that they played on

final_data <- left_join(full_stats, full_workout_data, by = "name") |> 
  rename(playing_team = team.x, drafted_team = team.y) |> 
  relocate(name, drafted_team, playing_team)

final_data
glimpse(final_data)

#One last thing, let's convert the height variable to a numeric using a function 
#Will need to use string split and split it into parts


height_convert <- function(string) {
  metrics <- strsplit(string, "-")[[1]]
  ft <- as.numeric(metrics[1])
  inc <- as.numeric(metrics[2])
  total_hgt <- (ft * 12) + inc
  return(total_hgt)
}
complete_data <- final_data |> 
  rowwise() |> 
  mutate(height = height_convert(height))
glimpse(complete_data)

#Now do the same for ppg data
final_pg_data <- left_join(per_game_stats, full_workout_data, by = "name") |> 
  rename(playing_team = team.x, drafted_team = team.y) |> 
  relocate(name, drafted_team, playing_team)

complete_pg_data <- final_pg_data |> 
  rowwise() |> 
  mutate(height = height_convert(height))
glimpse(complete_pg_data)

#Booyah. Data complete

write_csv(complete_data, "data/full_data.csv")
write_csv(complete_pg_data, "data/full_pg_data")

