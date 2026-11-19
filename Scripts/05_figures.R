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


## test plot 

## diet on midgration figure
plot_data <- rbind(
  data.frame(
    Predictor = names(coef(fit_boot)),
    Estimate = coef(fit_boot),
    SE = sqrt(diag(vcov(fit_boot))),
    Model = ("Diet only")))

plot_data <- subset(plot_data, Predictor != "(Intercept)")

ggplot(plot_data, aes(x = Estimate, y = Predictor)) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(
    aes(xmin = Estimate - 1.96 * SE,
        xmax = Estimate + 1.96 * SE),
    orientation = "y",
    width = 0.3,
    position = position_dodge(width = 0.5)
  ) + scale_y_discrete(labels = c("DietVertebrates" = "Vertebrates", "DietTerrestrialPlants" = "TerrestrialPlants",
                                  "DietSeeds" = "Seeds",
                                  "DietNectar" = "Nectar",
                                  "DietInvertebrates" = "Invertebrates",
                                  "DietFruit" = "Fruit",
                                  "DietAquaticPlants" = "AquaticPlants",
                                  "DietAquaticAnimals" = "AquaticAnimals")) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Coefficient Estimate (Log-Odds)",
    y = "Predictor",
    title = "Effects of Diet on Bird Migration"
  ) + theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.text.y = element_text(size = 11))


## diet + latitude on migration 

plot_data1 <- rbind(
  data.frame(
    Predictor = names(coef(fit_boot_abs_lat)),
    Estimate = coef(fit_boot_abs_lat),
    SE = sqrt(diag(vcov(fit_boot_abs_lat))),
    Model = ("Diet + latitude")))

plot_data1 <- subset(plot_data1, Predictor != "(Intercept)")

ggplot(plot_data1, aes(x = Estimate, y = Predictor, colour = Model)) +
  geom_point(position = position_dodge(width = 0.5), col = "blue") +
  geom_errorbar(
    aes(xmin = Estimate - 1.96 * SE,
        xmax = Estimate + 1.96 * SE),
    orientation = "y",
    width = 0.3,
    position = position_dodge(width = 0.5), col = "blue") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_y_discrete(labels = c("DietVertebrates" = "Vertebrates", "DietTerrestrialPlants" = "TerrestrialPlants",
                              "DietSeeds" = "Seeds",
                              "DietNectar" = "Nectar",
                              "DietInvertebrates" = "Invertebrates",
                              "DietFruit" = "Fruit",
                              "DietAquaticPlants" = "AquaticPlants",
                              "DietAquaticAnimals" = "AquaticAnimals")) +
  labs(
    x = "Coefficient Estimate (Log-Odds)",
    y = "Predictor",
    title = "Effects of Diet + Latitude on Bird Migration"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.text.y = element_text(size = 11))
  



