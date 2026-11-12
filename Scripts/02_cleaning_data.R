#install the necessary packages
install.packages(tidyverse)
#load packages 
library(tidyverse)

#select columns that will be tested
bird_behav_clean <- bird_behav |> 
  select(LogRangeSize,Species, Diet, Migration, scientificNameStd) |> 
  filter_out(Diet == "Ca")

#convert diet and migration into factors
bird_behav_clean <- bird_behav_clean |> 
  mutate(Diet = as.factor(Diet))

bird_behav_clean <- bird_behav_clean |> 
  mutate(Migration = as.factor(Migration))

#reorder factors 

bird_behav_clean_relevel <- bird_behav_clean |> 
  mutate(Migration = fct_relevel(Migration, "Sedentary", "PartiallyMigratory", "Migratory"))


#Phylogenic tree 

install.packages("ape")
library(ape)


trees <- readRDS("data/raw/birdTree.rds")


bird_tree <- trees

birds <- bird_behav_clean

bird_names <- birds$scientificNameStd

bird_names <- gsub(" ", "_", bird_names)

matched_species <- intersect(
  bird_names,
  bird_tree$tip.label
)



bird_tree_filtered <- keep.tip(
  bird_tree,
  matched_species
)


birds$tree_name <- gsub(
  " ", "_", birds$scientificNameStd
)

bird_data_phylo <- birds[
  birds$tree_name %in% bird_tree_filtered$tip.label &
    !is.na(birds$Diet) &
    !is.na(birds$Migration),
]


bird_data_phylo <- bird_data_phylo[
  !duplicated(bird_data_phylo$tree_name),]


bird_tree_filtered <- keep.tip(
  bird_tree_filtered,
  bird_data_phylo$tree_name)


bird_data_phylo <- bird_data_phylo[
  match(bird_tree_filtered$tip.label,
        bird_data_phylo$tree_name),
]



bird_data_phylo <- as.data.frame(bird_data_phylo)

rownames(bird_data_phylo) <- bird_data_phylo$tree_name


identical(
  rownames(bird_data_phylo),
  bird_tree_filtered$tip.label)


bird_data_phylo$Diet <- factor(
  bird_data_phylo$Diet)

bird_data_phylo$Migration <- factor(
  bird_data_phylo$Migration,
  levels = c(
    "Sedentary",
    "Partially Migratory",
    "Migratory"
  )
)
View(bird_data_phylo)

is.null(bird_tree_filtered$edge.length)
all(is.finite(bird_tree_filtered$edge.length))

