
## explore latitude data
str(avonet_sub)
head(avonet_sub)


## explore cleaned bird data

str(bird_behav_clean)
head(bird_behav_clean)
unique(bird_behav_clean$Diet)
unique(bird_behav_clean$Migration)

## explore phylogenic tree

str(bird_tree_filtered)

## explore bird data + phylogenic tree + latitude

str(bird_data_phylo)
unique(bird_data_phylo$Diet)
unique(bird_data_phylo$Migration)
head(bird_data_phylo)
