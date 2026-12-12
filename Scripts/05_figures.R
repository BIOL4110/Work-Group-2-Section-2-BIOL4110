### Main figures comparing our variables

install.packages("ggplot2")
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

## diet on migration figure
plot_data <- rbind(
  data.frame(
    Predictor = names(coef(fit_boot)),
    Estimate = coef(fit_boot),
    SE = sqrt(diag(vcov(fit_boot)))))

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


## diet + linear latitude term on migration 

plot_data1 <- rbind(
  data.frame(
    Predictor = names(coef(fit_boot_abs_lat)),
    Estimate = coef(fit_boot_abs_lat),
    SE = sqrt(diag(vcov(fit_boot_abs_lat)))
  ))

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

## diet + linear and quadratic latitude term on migration 
plot_data1 <- rbind(
  data.frame(
    Predictor = names(coef(PGLM_Quadratic)),
    Estimate = coef(PGLM_Quadratic),
    SE = sqrt(diag(vcov(PGLM_Quadratic)))
  ))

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
                              "DietAquaticAnimals" = "AquaticAnimals","I(scaled_abs_lat^2)" = "Latitude(quadratic)", "scaled_abs_lat" = "Latitude(linear)")) +
  labs(
    x = "Coefficient Estimate (Log-Odds)",
    y = "Predictor",
    title = "Effects of Diet + Latitude on Bird Migration"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.text.y = element_text(size = 11))

##Plotting phylogenetic tree
#Installing packages required for plotting phylogenetic tree

if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")
if (!requireNamespace("ggtree", quietly = TRUE)) {
  BiocManager::install("ggtree", update = FALSE, ask = FALSE)
}
library(ggtree)

#Using ggtree function to plot the phylogenetic tree
ggtree(bird_tree_filtered, layout = "circular", linewidth = 0.5)

#Making a table to compare model with linear latitude term only to model with linear and quadratic term
table <- data.frame(
  Model  = c("Linear", "Linear + Quadratic"),
  Loglik = round(c(fit_boot_abs_lat$logLik, PGLM_Quadratic$logLik)),
  AIC    = round(c(fit_boot_abs_lat$aic, PGLM_Quadratic$aic)),
  alpha  = c(fit_boot_abs_lat$alpha, PGLM_Quadratic$alpha))
table$dAIC <- table$AIC - min(table$AIC)
table

