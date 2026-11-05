#install the necessary packages
install.packages(tidyverse)
#load packages 
library(tidyverse)

#select columns that will be tested
bird_behav_clean <- bird_behav |> 
  select(LogRangeSize,Species, Diet, Migration, scientificNameStd) |> 
  filter_out(Diet == "Ca")
