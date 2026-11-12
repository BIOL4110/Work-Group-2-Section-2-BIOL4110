##install packages
install.packages("VGAM")

##access them in library
library(VGAM)

bird_behav_clean_relevel <- bird_behav_clean |> 
  mutate(Migration = fct_relevel(Migration, "Sedentary", "PartiallyMigratory", "Migratory"))



##perform multinomial logistic regression test

bird_lrt <- vglm(Migration ~ Diet,
                 data = bird_behav_clean_relevel,
                 family = multinomial)

##create null model

bird_lrt0 <- update(bird_lrt, . ~  1)

##test if there's is sig. dif. from null model

lrtest(bird_lrt0, bird_lrt)

##review results of logistic regression
summary(bird_lrt)