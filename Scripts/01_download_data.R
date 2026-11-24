### Initial install of bird data package 

# Install devtools if not available
if(!"remotes" %in% installed.packages()[,"Package"]) install.packages("remotes")

# Install traitdata package from Github
remotes::install_github("RS-eco/traitdata", build = F, build_vignettes = F, force=T)

library(traitdata)

data(bird_behav)


#Getting avonet dataset for latitude
avonet <- read.csv("data/raw/AVONET Supplementary dataset 1 (1).csv")