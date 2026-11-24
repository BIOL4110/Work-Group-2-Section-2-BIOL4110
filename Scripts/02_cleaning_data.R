### Data cleaning and introducing additional variables (phylogenetic tree & Latitude)

#install the necessary packages
install.packages("tidyverse")
install.packages("phylolm")
#load packages 
library(tidyverse)
library(dplyr)
library(ape)
library(phytools)
library(devtools)
library(phylolm)

#Downloading data
# Install devtools if not available
if(!"remotes" %in% installed.packages()[,"Package"]) install.packages("remotes")

# Install traitdata package from Github
remotes::install_github("RS-eco/traitdata", build = F, build_vignettes = F, force=T)

library(traitdata)

data(bird_behav)

#Getting avonet dataset and making sure species name format matches the format in our bird_behav dataset, also creating a column for absolute latitude
avonet <- read.csv("data/raw/AVONET Supplementary dataset 1 (1).csv")

avonet_sub <- avonet |>
  mutate(scientificNameStd = trimws(Species3),
         abs_lat = abs(Centroid.Latitude)) |>
  select(scientificNameStd, abs_lat) |>
  filter(!is.na(abs_lat)) |> 
  distinct(scientificNameStd, .keep_all = TRUE)

#select columns that will be tested from bird_behav dataset
bird_behav_clean <- bird_behav |> 
  select(Species, Diet, Migration, scientificNameStd) |> 
  filter_out(Diet == "Ca") |> 
  mutate(scientificNameStd = trimws(scientificNameStd))

#Joining the avonet_subset data to our bird_behav_clean data by scientific name so that abs_lat is added to the dataset
#Filtering out rows that has NA for abs_lat
bird_behav_clean <- bird_behav_clean |> left_join(avonet_sub, by = "scientificNameStd") |> 
  filter(!is.na(abs_lat))

#Saving tree in bird_tree

trees <- readRDS("data/raw/birdTree.rds")
bird_tree <- trees


#saving bird_behav_clean as object birds and scientific names as bird_names
birds <- bird_behav_clean

bird_names <- birds$scientificNameStd

#Formatting so that the taxa names from bird_names will match with the species names on the tree and filtering so that only the names on the tree that match our dataset are kept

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
    !is.na(birds$Migration) &
    !is.na(birds$abs_lat),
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
    "PartiallyMigratory",
    "Migratory"
  )
)
View(bird_data_phylo)

is.null(bird_tree_filtered$edge.length)
all(is.finite(bird_tree_filtered$edge.length))

#Changing migration category to contain only migrant and sedentary by grouping previous "Migratory" and "PartiallyMigratory" occurrances as one into "migrant" and leaving "Sedentary" as is
bird_data_phylo$Migration <- ifelse(bird_data_phylo$Migration == "Sedentary", "Sedentary", "Migrant")


#Binning the migration column cells into 0 if cell contains text "Sedentary" or 1 if cell contains "Migrant" to prepare for phylogenetic glm
bird_data_phylo$Migration_bin <- ifelse(bird_data_phylo$Migration == "Sedentary", 0, 1)

#Releveling diet category to set generalist as referance
bird_data_phylo$Diet <- relevel(bird_data_phylo$Diet, ref = "Generalist")


