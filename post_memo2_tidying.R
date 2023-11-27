total_stats_workout <- read_csv("data/full_data.csv")
pg_stats_workout <- read_csv("data/full_pg_data")


glimpse(total_stats_workout)
#Need to make positions a factor
#Need to make workout type a factor

total_stats_workout |> distinct(position)
position_levels <- c("QB", "RB", "WR", "TE", "K", "P", "FB", "OG", "OT", "C", "DT", "LB", "CB", "S")
workout_levels <- c("Combine", "Pro Day")

total_stat_work <- total_stats_workout |> mutate(
  position = fct(position, position_levels),
  type = fct(type, workout_levels)
)

write_csv(total_stat_work, "data/FINAL_total_data.csv")

glimpse(pg_stats_workout)
#same edits

pg_stat_work <- pg_stats_workout |> mutate(
  position = fct(position, position_levels),
  type = fct(type, workout_levels)
)
glimpse(pg_stat_work)

write_csv(pg_stat_work, "data/FINAL_pg_data.csv")
