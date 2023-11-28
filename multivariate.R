library(tidyverse)
library(knitr)
total <- read_csv("data/FINAL_total_data.csv")
pg <- read_csv("data/FINAL_pg_data.csv")



workout_vars = list("height", "weight", "arm", "hand", "forty_dash", "shuttle", "cone", "vert", "broad", "bench")

pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(bench, position)) +
  geom_violin(fill = "red4")



for (i in workout_vars) {
    plot <- pg |> 
      ggplot(aes(x = .data[[i]], y = position)) +
      geom_violin(fill = "red4") +
      labs(title = paste("Violin Plot of", i, "by Position"))
  folder_path <- path.expand("~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots/workout_violins")
  ggsave(filename = str_c("violin_", i, ".png"), plot, path = folder_path)
}

#Forty, height, Shuttle, weight are unique, broad for tight ends

forty <- pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(forty_dash, position)) +
  geom_violin(fill = "red4") +
  labs(title = "Forty Yard Dash Times by Position", x = "Forty Time (s)", y = "Position")

height <- pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(height, position)) +
  geom_violin(fill = "red4") +
  labs(title = "Height by Position", x = "Height (in)", y = "Position")

shuttle <- pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(shuttle, position)) +
  geom_violin(fill = "red4") +
  labs(title = "Shuttle Run Times by Position", x = "Shuttle Time (s)", y = "Position")

weight <- pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(weight, position)) +
  geom_violin(fill = "red4") +
  labs(title = "Weight by Position", x = "Weight (lbs)", y = "Position")

broad <- pg |> 
  filter(position == "QB" | position == "RB" | position == "WR" | position == "TE") |> 
  ggplot(aes(broad, position)) +
  geom_violin(fill = "red4") +
  labs(title = "Broad Jump by Position", x = "Broad Jump (in)", y = "Position")

ggsave(filename = "workout_violin_forty.png", forty, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")
ggsave(filename = "workout_violin_height.png", height, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")
ggsave(filename = "workout_violin_shuttle.png", shuttle, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")
ggsave(filename = "workout_violin_weight.png", weight, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")
ggsave(filename = "workout_violin_broad.png", broad, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


#QB - weight

qb_wt_fppg <- pg |> 
  filter(position == "QB" & !is.na(weight)) |> 
  ggplot(aes(weight, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Quarterback Fantasy Points per Game vs Weight", x = "Weight (lbs)", y = "Fantasy Points per Game")
ggsave(filename = "qb_fppg_wt.png", qb_wt_fppg, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


pg |> 
  filter(position == "QB" & !is.na(weight)) |> 
  ggplot(aes(weight, pass_yards)) +
  geom_point() +
  geom_smooth(method = "loess")

pg |> 
  filter(position == "QB" & !is.na(weight)) |> 
  ggplot(aes(weight, pass_touchdowns)) +
  geom_point() +
  geom_smooth(method = "loess")

pg |> 
  filter(position == "QB" & !is.na(weight)) |> 
  ggplot(aes(weight, interceptions)) +
  geom_point() +
  geom_smooth(method = "loess")

qb_to_wt <- pg |> 
  filter(position == "QB" & !is.na(weight)) |>
  mutate(turnovers = interceptions + fumbles_lost) |> 
  ggplot(aes(weight, turnovers)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Quarterback Turnovers per Game vs Weight", x = "Weight (lbs)", y = "Turnovers per Game")
ggsave(filename = "qb_to_wt.png", qb_to_wt, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


#QB - broad

pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |> 
  ggplot(aes(broad, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess")


pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |> 
  ggplot(aes(broad, pass_yards)) +
  geom_point() +
  geom_smooth(method = "loess")

pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |> 
  ggplot(aes(broad, pass_touchdowns)) +
  geom_point() +
  geom_smooth(method = "loess")

qb_int_br <- pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |> 
  ggplot(aes(broad, interceptions)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Quarterback Interceptions vs Broad Jump", x = "Broad Jump (in)", y = "Interceptions per Game")
ggsave(filename = "qb_int_br.png", qb_int_br, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


qb_fum_br <- pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |> 
  ggplot(aes(broad, fumbles_lost)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Quarterback Fumbles Lost vs Broad Jump", x = "Broad Jump (in)", y = "Fumbles Lost per Game")
ggsave(filename = "qb_fum_br.png", qb_fum_br, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


pg |> 
  filter(position == "QB" & !is.na(broad) & broad > 30) |>
  mutate(turnovers = interceptions + fumbles_lost) |> 
  ggplot(aes(broad, turnovers)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4")

#QB - broad and weight

qb_fp_br_wt <- pg |> 
  filter(position == "QB" & !is.na(broad) & !is.na(weight) & broad > 30) |> 
  ggplot(aes(x = cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130)), 
             y = cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250)), 
             fill = fantasy_points)) +
  geom_tile()
ggsave(filename = "qb_fp_br_wt.png", qb_fp_br_wt, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


pg |> 
  filter(position == "QB" & !is.na(broad) & !is.na(weight) & broad > 30) |> 
  ggplot(aes(x = cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130)), 
             y = cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250)), 
             fill = pass_yards)) +
  geom_tile()
pg |> 
  filter(position == "QB" & !is.na(broad) & !is.na(weight) & broad > 30) |> 
  ggplot(aes(x = cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130)), 
             y = cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250)), 
             fill = pass_touchdowns)) +
  geom_tile()
pg |> 
  filter(position == "QB" & !is.na(broad) & !is.na(weight) & broad > 30) |> 
  ggplot(aes(x = cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130)), 
             y = cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250)), 
             fill = interceptions)) +
  geom_tile()
pg |> 
  filter(position == "QB" & !is.na(broad) & !is.na(weight) & broad > 30) |> 
  ggplot(aes(x = cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130)), 
             y = cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250)), 
             fill = fumbles_lost)) +
  geom_tile()

#Done with QBs


