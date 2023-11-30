library(tidyverse)

per_game <- read_csv("data/FINAL_pg_data.csv")

names(per_game)

codebook <-
  tibble(
    variables = names(per_game),
    descriptions = c("name of player", 
                     "team player was drafted to, FA indicates undrafted free agent",
                     "team player most recently played for",
                     "position of player",
                     "total games played in most recent year recording a stat",
                     "fantasy points scored per game",
                     "passes completed per game",
                     "passes attempted per game",
                     "passing yards recorded per game",
                     "passing touchdowns recorded per game",
                     "interceptions thrown per game",
                     "number of times player carried the ball as a rusher per game",
                     "rushing yards recorded per game",
                     "rushing touchdowns recorded per game",
                     "receptions caught per game",
                     "passes attempted to the player per game",
                     "receiving yards recorded per game",
                     "receiving touchdowns recorded per game",
                     "number of times player dropped the ball per game",
                     "number of times player dropped the ball and the other team recovered per game",
                     "year player worked out pre-draft",
                     "type of workour player completed",
                     "height of player in inches",
                     "weight of player in pounds",
                     "arm length of player in inches",
                     "hand length of player in inches",
                     "forty yard dash (straight sprint) time in seconds",
                     "percentile of forty yard dash time by position",
                     "shuttle run (sprint with cuts in multiple directions) time in seconds",
                     "percentile of shuttle run time by position",
                     "cone drill (running in a square) time in seconds",
                     "percentile of cone drill time by position",
                     "vertical jump measurement in inches",
                     "percentile of vertical jump by position",
                     "broad jump measurement in inches",
                     "percentile of broad jump by position",
                     "bench press (repetitions of 225 pounds) measurement",
                     "percentile of bench press by position")
  )

codebook

write_csv(codebook, "data/codebook.csv")
