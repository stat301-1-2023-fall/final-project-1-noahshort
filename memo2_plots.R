library(tidyverse)

x_total_stats <- read_csv("data/full_data.csv")
pg_stats <- read_csv("data/full_pg_data")
workout_data <- read_csv("data/workout_data.csv")

x_total_stats |> 
  distinct(position)

position_levels = c("QB", "RB", "WR", "TE", "FB", "P", "K", "S", "OG", "LB", "CB", "OT", "DT", "C")

total_stats <- x_total_stats |> 
  mutate(
    position = fct(position, position_levels)
  )

workout_data


workout_data |> 
  mutate(
    drafted = if_else(
      team == "FA",
      "No",
      "Yes"
    )
  ) |> 
  ggplot(aes(drafted)) +
  geom_bar() +
  facet_wrap(~ type, nrow = 2) +
  labs(title = "Raw Number of Players Drafted and Not Drafted by Workout Type", x = "Draft Result", y = "Count")

total_stats |> 
  ggplot(aes(forty_dash, color = position)) +
  geom_freqpoly(fill = 0.5) +
  labs(x = "40 Yard Dash Time", title = "Forty Yard Dash Time by Position", color = "Position")
  

pg_stats |> 
  filter(position == "WR" & games_played >= 5) |> 
  ggplot(aes(forty_dash, receiving_touchdowns)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Receiving Touchdowns per Game vs. 40-Yard Dash Times", x = "40 Yard Dash", y = "Receiving Touchdowns per Game")


