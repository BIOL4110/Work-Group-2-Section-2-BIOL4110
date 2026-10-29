install.packages("ggplot2")
library(traitdata)
library(ggplot2)

# Checking how many different diets
unique(bird_behav$Diet)

# Assigning behavior data to workable variable
birds <- bird_behav

# Stacked bar graph showing each diet types migratory status in proportions
ggplot(birds, aes(x = Diet, fill = Migration)) +
  geom_bar(position = "fill") +
  labs(
    x = "Dietary category",
    y = "Proportion of bird species",
    fill = "Migration status"
  ) +
  theme_bw()
