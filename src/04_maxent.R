library(terra)
library(dismo)
library(tidyverse)
library(rJava)

#start with env variables
#load in rasters for creating the models.

#load in rasters for predicting steps
#present day prediction
pp_predictors_final <- stack('./outputs/data_proc/present_final/pp_predictors_final.tiff')
pl_predictors_final <- stack('./outputs/data_proc/present_final/pl_predictors_final.tiff')

#future prediction
future_files <- list.files(path = './outputs/data_proc/future_final', all.files = TRUE, full.names = TRUE)
future_files <- future_files[3:5]

#load in the rasters
future_layers <- lapply(future_files, function(i){stack(i)})

#assign names to the list. this is based on the order of "source" attribute, which is only visible when bringing in above with rast/a SpatRaster
names(future_layers) <- c("ssp126_2081-2100", "ssp370_2081-2100", "ssp585_2081-2100")

list2env(future_layers, .GlobalEnv)
 
# #last, need to rename present day to match future
layer_names <- c('wc2_18', 'wc2_2', 'wc2_3', 'wc2_5', 'wc2_8', 'wc2_17')

pp_predictors_final <- setNames(pp_predictors_final, layer_names)
pl_predictors_final <- setNames(pl_predictors_final, layer_names)


#next, bring in the point file
points_all_sp <- read.csv('./data_clean/cleaned_points.csv')

#next up is to remove any points with NA predictor variable values.
coordinates(points_all_sp) <- ~coords.x1+coords.x2
rast_values <- raster::extract(pp_predictors_final, points_all_sp)
points_all_sp <- as.data.frame(points_all_sp)
points_all_sp <- cbind(points_all_sp,rast_values)


#need to break up points to individual species
pp_points <- points_all_sp %>% dplyr::filter(species == 'Platanthera praeclara')
pl_points <- points_all_sp %>% dplyr::filter(species == 'Platanthera leucophaea')

#maxent only wants points
pp_points <- pp_points %>% select('coords.x1', 'coords.x2')
pl_points <- pl_points %>% select('coords.x1', 'coords.x2')

###go look at ENM eval for best model performance
pp_model <- 
      maxent(x=pp_predictors_final,
             p=pp_points,
             removeDuplicates=TRUE, args=c(
      'maximumbackground=10000',
      'defaultprevalence=1.00',
      'betamultiplier=1',
      'plots=true',
      'pictures=true',
      'linear=true',
      'quadratic=true',
    'product=false',
    'threshold=false',
    'hinge=true',
    'threads=12',
    'responsecurves=true',
    'jackknife=true',
    'askoverwrite=false',
    'replicates=10',
    'replicatetype=crossvalidate'),
    path = './outputs/maxent/pp')

pl_model <- 
  maxent(x=pl_predictors_final,
         p=pl_points,
         removeDuplicates=TRUE, args=c(
           'maximumbackground=10000',
           'defaultprevalence=1.00',
           'betamultiplier=2',
           'plots=true',
           'pictures=true',
           'linear=true',
           'quadratic=true',
           'product=false',
           'threshold=false',
           'hinge=true',
           'threads=12',
           'responsecurves=true',
           'jackknife=true',
           'askoverwrite=false',
           'replicates=10',
           'replicatetype=crossvalidate'),
         path = './outputs/maxent/pl')


#before doing predictions, going to pull in the variable importance and write to csv.
MaxEnt_list <- list(pp_model)

write.csv(MaxEnt_list[[1]]@results, './outputs/maxent/pp_result.csv')

MaxEnt_list <- list(pl_model)

write.csv(MaxEnt_list[[1]]@results, './outputs/maxent/pl_result.csv')
