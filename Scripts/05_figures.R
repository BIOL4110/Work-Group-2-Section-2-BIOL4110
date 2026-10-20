data("trait_glossary")


birds <- bird_behav
unique(bird_behav$Diet)
unique(bird_behav$Foraging)

install.packages("ggplot2")

library(ggplot2)

ggplot(birds, aes(x = Diet, fill = Migration)) +
  geom_bar(position = "fill") +
  labs(
    x = "Dietary category",
    y = "Proportion of bird species",
    fill = "Migration status"
  ) +
  theme_bw()
