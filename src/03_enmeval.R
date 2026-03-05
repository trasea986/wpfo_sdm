library(terra)
library(tidyverse)
library(ENMeval)
#for some reason the next two are required by ENMeval but did not install or load when I updated the package, so manual load
library(ecospat)
library(rangeModelMetadata)

#this script largely will not work due to memory issues, and will need to have the parts run on the cluster. even on a cluster, LISY is problematic

#see bottom of script for importing the outputs from the cluster to determine best models for 04_maxent.R

#start by bringing in the final point file for all fo the species
points_all_sp <- read.csv('./data_clean/cleaned_points.csv')

#need to break up points to individual species
pp_points <- points_all_sp %>% dplyr::filter(species == 'Platanthera praeclara')
pl_points <- points_all_sp %>% dplyr::filter(species == 'Platanthera leucophaea')

#delete species column
pp_points$species <- NULL
pl_points$species <- NULL

#read in all of the model predictors which were cropped per species
#note that raster stacks are needed here and that SpatRaster does not work

###FOR INTIAL GRANT
pp_predictors_final <- terra::rast('./outputs/data_proc/present_final/pp_predictors_final.tiff')
pl_predictors_final <- terra::rast('./outputs/data_proc/present_final/pl_predictors_final.tiff')

#Next is to run ENMeval to check regularization multiplier values
#set up model list to test
tune_args_list  <- list(fc = c("L","Q","LQ","LQH", "H"), rm = 1:5)

#running enmeval independently to make watching progress easier
enmeval_results_pp <- ENMevaluate(pp_points, pp_predictors_final, n.bg=10000, tune.args = tune_args_list, partitions='randomkfold', algorithm='maxnet')
enmeval_results_pl <- ENMevaluate(pl_points, pl_predictors_final, n.bg=10000, tune.args = tune_args_list, partitions='randomkfold', algorithm='maxnet')

#pull out the best model
#this shows best regularization and fitting types
pp_eval <- eval.results(enmeval_results_pp)
pl_eval <- eval.results(enmeval_results_pl)


#write the best model
write.csv(pp_eval, "./outputs/enmeval/pp_eval.csv")
write.csv(pl_eval, "./outputs/enmeval/pl_eval.csv")
