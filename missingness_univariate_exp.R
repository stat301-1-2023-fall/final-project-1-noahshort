total <- read_csv("data/FINAL_total_data.csv")
per_game <- read_csv("data/FINAL_pg_data.csv")


library(tidyverse)
library(naniar)
library(knitr)
missingness <- kable(miss_var_summary(total))
miss_var_summary(per_game)


writeLines(as.character(missingness), "missingness.html")


for (i in names(per_game)) {
  if (is.numeric(per_game[[i]])) {
    plot <- per_game |> 
      ggplot(aes(x = .data[[i]])) +
      geom_histogram() +
      labs(title = paste("Histogram of", i))
  } else {
    plot <- per_game |> 
      filter(!is.na(per_game))
      ggplot(aes(x = .data[[i]])) +
      geom_bar() +
      labs(title = paste("Bar plot of", i))
  }
  folder_path <- path.expand("~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots/univariate")
  ggsave(filename = str_c("univariate_", i, ".png"), plot, path = folder_path)
}

#Targets
#Position
#Type
#Drafted Team - new variable

positional <- per_game |> 
  ggplot(aes(x = fct_infreq(position))) +
  geom_bar(fill = "red4") +
  labs(title = "Positional Breakdown", x = "Position", y = "Count")

ggsave("positional.png", positional, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")



drafted <- per_game |> 
  filter(!is.na(type)) |>
  mutate(
    drafted = if_else(drafted_team == "FA", "NO", "YES"),
    .before = 1
  ) 
draftedp <- drafted |> 
  ggplot(aes(fill = drafted, x = type, y = after_stat(count))) +
  geom_bar(position = "stack", stat = "count") +
  labs(title = "Workout Type", x = "Setting", y = "Proportion", fill = "Was Player Drafted?") 
ggsave("drafted.png", draftedp, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")

drafted |> 
  summarize(
    .by = c(type, drafted),
    n = n()
  )

targets <- per_game |> 
  filter(targets > 0) |> 
  ggplot(aes(targets)) +
  geom_histogram(binwidth = 0.2, boundary = 0, fill = "red4") +
  labs(title = "Player Targets per Game", x = "Targets per Game", y = "Count")
ggsave("targets.png", targets, path = "~/Desktop/stat-301-1/final_project/final-project-1-noahshort/plots")



