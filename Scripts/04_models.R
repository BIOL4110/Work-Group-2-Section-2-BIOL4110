#Fitting Phylogenetic GLM of diet on migration and accounting for phylogeny

fit_boot <- phyloglm(Migration_bin ~ Diet, data = bird_data_phylo, phy = bird_tree_filtered, method = "logistic_MPLE", boot = 10)
summary(fit_boot)

#Fitting phylogenetic GLM with diet and absolute latitude as covariates on migration, accounting for phylogeny

fit_boot_abs_lat <- phyloglm(Migration_bin ~ Diet + abs_lat, data = bird_data_phylo, phy = bird_tree_filtered, method = "logistic_MPLE", btol = 30)
