### Checking Model Assumptions and Running our statistical tests 

#Installing packages needed to test model assumptions and run models
install.packages("car")
install.packages("phylolm")

#Loading in packages
library(car)
library(phylolm)

#Testing Model Assumptions
#Checking that tree is ultrametric and there are only 2 branch offs each time

is.ultrametric(bird_tree_filtered)
is.binary(bird_tree_filtered)

#Checking that all branch lengths are above zero
any(bird_tree_filtered$edge.length <= 0)

#Checking that collinearity is not an issue between predictors

vif(glm(Migration_bin ~ Diet + scaled_abs_lat, data = bird_data_phylo, family = binomial))


#Fitting Phylogenetic GLM of diet on migration and accounting for phylogeny
fit_boot <- phyloglm(Migration_bin ~ Diet, data = bird_data_phylo, phy = bird_tree_filtered, method = "logistic_MPLE", boot = 10)
summary(fit_boot)


#Fitting phylogenetic GLM with diet and only the linear term for scaled absolute latitude as covariates on migration, accounting for phylogeny
fit_boot_abs_lat <- phyloglm(Migration_bin ~ Diet + scaled_abs_lat, data = bird_data_phylo, phy = bird_tree_filtered, method = "logistic_MPLE", boot = 10)
summary(fit_boot_abs_lat)

#Fitting phylogenetic GLM with diet and a linear and quadratic term for scaled absolute latitude as covariates on migration, accounting for phylogeny
PGLM_Quadratic <- phyloglm(Migration_bin ~ Diet + scaled_abs_lat + I(scaled_abs_lat^2), data = bird_data_phylo, phy = bird_tree_filtered, method = "logistic_MPLE", btol = 20)
summary(PGLM_Quadratic)
