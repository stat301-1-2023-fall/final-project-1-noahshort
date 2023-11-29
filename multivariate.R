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
  ggplot(aes(x = as.numeric(cut(broad, breaks = c(30, 100, 105, 110, 115, 120, 125, 130))), 
             y = as.numeric(cut(weight, breaks = c(200, 205, 210, 215, 220, 225, 230, 235, 240, 245, 250))), 
             fill = fantasy_points)) +
  geom_tile() +
  labs(title = "Quarterback Fantasy Points per Game vs Broad Jump and Weight",
       x = "Broad Jump (in)",
       y = "Weight (lbs)")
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

#RB - shuttle run

pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  ggplot(aes(shuttle, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess")

pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  ggplot(aes(shuttle, rush_yards)) +
  geom_point() +
  geom_smooth(method = "loess")

rb_td_shuttle <- pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  mutate(tds = rush_touchdowns + receiving_touchdowns) |> 
  ggplot(aes(shuttle, tds)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Running Back Touchdowns per Game vs Shuttle Run",
       x = "Shuttle Run (s)",
       y = "Touchdowns per Game")
ggsave(filename = "rb_td_shuttle.png", rb_td_shuttle, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  ggplot(aes(shuttle, rush_touchdowns)) +
  geom_point() +
  geom_smooth(method = "loess") 

rb_tar_shuttle <- pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  ggplot(aes(shuttle, targets)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Running Back Targets per Game vs Shuttle Run",
       x = "Shuttle Run (s)",
       y = "Targets per Game")
ggsave(filename = "rb_tar_shuttle.png", rb_tar_shuttle, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")



rb_tar_fppg <- pg |> 
  filter(position == "RB" & !is.na(shuttle)) |> 
  ggplot(aes(targets, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Running Back Fantasy Points per Game vs Targets per Game",
       x = "Targets per Game",
       y = "Fantasy Points per Game")
ggsave(filename = "rb_tar_fppg.png", rb_tar_fppg, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#RB - forty

rb_40_fppg <- pg |> 
  filter(position == "RB" & !is.na(forty_dash)) |> 
  ggplot(aes(forty_dash, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Running Back Fantasy Points per Game vs Forty Yard Dash Time",
      x = "Forty Time (s)",
      y = "Fantasy Points per Game")
ggsave(filename = "rb_40_fppg.png", rb_40_fppg, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


rb_40_ry <- pg |> 
  filter(position == "RB" & !is.na(forty_dash)) |> 
  ggplot(aes(forty_dash, rush_yards)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Running Back Rushing Yards per Game vs Forty Yard Dash Time",
       x = "Forty Time (s)",
       y = "Rushing Yards per Game")
ggsave(filename = "rb_40_ry.png", rb_40_ry, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#RB - forty and shuttle

breaks <- c(4.3, 4.35, 4.4, 4.45, 4.5, 4.55, 4.6, 4.65, 4.7, 4.75, 4.8)
rb_shuttle_40_tar <- pg |> 
  filter(position == "RB" & !is.na(forty_dash) & !is.na(shuttle)) |> 
  mutate(tds = rush_touchdowns + receiving_touchdowns) |> 
  ggplot(aes(x = as.numeric(cut(forty_dash, breaks = c(4.3, 4.35, 4.4, 4.45, 4.5, 4.55, 4.6, 4.65, 4.7, 4.75, 4.8))), 
             y = as.numeric(cut(shuttle, breaks = c(3.9, 4.0, 4.1, 4.2, 4.3, 4.4, 4.5, 4.6, 4.7))), 
             fill = targets)) +
  geom_tile() +
    labs(title = "Running Back Targets per Game by Shuttle and Forty Yard Dash Times",
       x = "Forty Yard Dash Time (s)",
       y = "Shuttle Run Time (s)")
ggsave(filename = "rb_shuttle_40_tar.png", rb_shuttle_40_tar, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#Done with RB

#WR - forty and broad
#WR forty

wr_fppg_40 <- pg |> 
  filter(position == "WR" & !is.na(forty_dash)) |> 
  ggplot(aes(forty_dash, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Wide Receiver Fantasy Points per Game vs Forty Yard Dash Time",
       x = "Forty Time (s)",
       y = "Fantasy Points per Game")
ggsave(filename = "wr_fppg_40.png", wr_fppg_40, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


wr_rectd_40 <- pg |> 
  filter(position == "WR" & !is.na(forty_dash) & forty_dash < 4.7) |>
  ggplot(aes(forty_dash, receiving_touchdowns)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Wide Receiver Receiving Touchdowns per Game vs Forty Yard Dash Time",
       x = "Forty Time (s)",
       y = "Receiving Touchdowns per Game")
ggsave(filename = "wr_rectd_40.png", wr_rectd_40, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#WR Broad

wr_fppg_broad <- pg |> 
  filter(position == "WR" & !is.na(broad) & broad > 100) |>
  ggplot(aes(broad, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Wide Receiver Fantasy Points per Game vs Broad Jump",
       x = "Broad Jump (in)",
       y = "Fantasy Points per Game")
ggsave(filename = "wr_fppg_broad.png", wr_fppg_broad, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#WR Broad and Forty


wr_tar_40_broad <- pg |> 
  filter(position == "WR" & !is.na(forty_dash) & !is.na(broad)) |> 
  ggplot(aes(x = cut(forty_dash, breaks = c(4.2, 4.3, 4.4, 4.5, 4.6, 4.7, 4.8)), 
             y = cut(broad, breaks = c(0, 100, 105, 110, 115, 120, 125, 130, 135, 140, 145, 180)), 
             fill = targets)) +
  geom_tile() +
  labs(title = "Wide Receiver Targets per Game by Broad Jump and Forty Yard Dash Times",
       x = "Forty Yard Dash Time (s)",
       y = "Broad Jump (in)")
ggsave(filename = "wr_tar_40_broad.png", wr_tar_40_broad, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


#TE height 

te_ht <- pg |> 
  filter(position == "TE" & !is.na(height)) |> 
  ggplot(aes(height)) +
  geom_histogram(binwidth = 0.5, boundary = 72, fill = "red4") +
  labs(title = "Univariate Distribution of Tight End Height",
       x = "Height (in)",
       y = "Count")
ggsave(filename = "te_ht.png", te_ht, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


te_fppg_ht <- pg |> 
  filter(position == "TE" & !is.na(height)) |> 
  ggplot(aes(height, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Tight End Fantasy Points per Game vs Height",
      x = "Height (in)",
      y = "Fantasy Points per Game")
ggsave(filename = "te_fppg_ht.png", te_fppg_ht, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#TE weight
te_fppg_wt <- pg |> 
  filter(position == "TE" & !is.na(weight)) |> 
  ggplot(aes(weight, fantasy_points)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Tight End Fantasy Points per Game vs Weight",
       x = "Weight (lbs)",
       y = "Fantasy Points per Game")
ggsave(filename = "te_fppg_wt.png", te_fppg_wt, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")


te_rectd_wt <- pg |> 
  filter(position == "TE" & !is.na(weight)) |> 
  ggplot(aes(weight, receiving_touchdowns)) +
  geom_point() +
  geom_smooth(method = "loess", color = "red4") +
  labs(title = "Tight End Receiving Touchdowns per Game vs Weight",
       x = "Weight (lbs)",
       y = "Touchdowns per Game")
ggsave(filename = "te_rectd_wt.png", te_rectd_wt, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

#Te height and weight

te_fppg_wt_ht <- pg |> 
  filter(position == "TE" & !is.na(weight) & !is.na(height)) |> 
  ggplot(aes(x = cut(height, breaks = c(70, 72, 74, 76, 78, 80, 82)), 
             y = cut(weight, breaks = c(210, 220, 230, 240, 250, 260, 270, 280)), 
             fill = fantasy_points)) +
  geom_tile() +
  labs(title = "Tight End Fantasy Points per Game vs Height and Weight",
       x = "Height (in)",
       y = "Weight (lbs)",
       fill = "Fantasy Points per Game"
  )
ggsave(filename = "te_fppg_wt_ht.png", te_fppg_wt_ht, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")
