library(tidyverse)
library(terra) #Hijmans created to help speed up some functions from the raster package. This uses SpatRaster objects. Using this going forward.
library(corrplot)
library(caret)
library(sp)
library(tidyterra)
library(cowplot)
library(rnaturalearthdata)
library(rnaturalearth)
library(sf)

#defining projection object in case this is run not after complete the 01 script
projection <- "ESRI:102008"

#start by bringing in the final point file for all fo the species
points_all_sp <- read.csv('./data_clean/cleaned_points.csv')
points_all_sp_spatial <- vect(points_all_sp,geom=c("coords.x1", "coords.x2"), crs=projection)


#going to move species to first column to match general example data trends / if this was to be exported to run in maxent outside of R
points_all_sp <- points_all_sp %>% dplyr::select(species, everything())

#create list of env data
bio_files <- list.files(path = './data_raw/present', pattern = '*.tif', all.files = TRUE, full.names = TRUE)




#load in the rasters
bio_layers <- rast(bio_files)

#going to do an initial crop of NW hemisphere to speed up reprojection prior to dealing with correlated variables
ext <- rast(xmin=-180, xmax=-45, ymin=20, ymax=85)
crs(ext) <- crs(bio_layers$wc2.1_5m_bio_1)
bio_layers <- crop(bio_layers, ext)

#reproject points to albers equal area conic for extract and remove correlated variables steps

#trying to project the whole stack failed ("rasterization failed"?), and lapply crashed computer. for loops also froze. because of how long this takes, going straight to write these files to disk and then import

terra::project(bio_layers[[1]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio1.tif", overwrite=TRUE)
terra::project(bio_layers[[2]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio2.tif", overwrite=TRUE)
terra::project(bio_layers[[3]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio3.tif", overwrite=TRUE)
terra::project(bio_layers[[4]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio4.tif", overwrite=TRUE)
terra::project(bio_layers[[5]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio5.tif", overwrite=TRUE)
terra::project(bio_layers[[6]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio6.tif", overwrite=TRUE)
terra::project(bio_layers[[7]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio7.tif", overwrite=TRUE)
terra::project(bio_layers[[8]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio8.tif", overwrite=TRUE)
terra::project(bio_layers[[9]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio9.tif", overwrite=TRUE)
terra::project(bio_layers[[10]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio10.tif", overwrite=TRUE)
terra::project(bio_layers[[11]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio11.tif", overwrite=TRUE)
terra::project(bio_layers[[12]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio12.tif", overwrite=TRUE)
terra::project(bio_layers[[13]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio13.tif", overwrite=TRUE)
terra::project(bio_layers[[14]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio14.tif", overwrite=TRUE)
terra::project(bio_layers[[15]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio15.tif", overwrite=TRUE)
terra::project(bio_layers[[16]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio16.tif", overwrite=TRUE)
terra::project(bio_layers[[17]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio17.tif", overwrite=TRUE)
terra::project(bio_layers[[18]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio18.tif", overwrite=TRUE)
terra::project(bio_layers[[19]], projection, method="bilinear", mask=TRUE, filename = "./outputs/data_proc/present_repro/present_reprojected_bio19.tif", overwrite=TRUE)

#load in. also not name change for later steps, so even if running the script the first time, run the following lines
bio_files_repro <- list.files(path = './outputs/data_proc/present_repro', pattern = '*.tif', all.files = TRUE, full.names = TRUE)
bio_layers_repro <- rast(bio_files_repro)


#next we will focus on removing correlated variables
#first, extract the predictors at the point files
extracted_vals <- extract(bio_layers_repro, points_all_sp[2:3])

#convert to df
extracted_df <- as.data.frame(extracted_vals)

#remove ID column
extracted_df <- extracted_df[,-1]

#calculate the correlation among our variables at our points
mydata.cor <- cor(extracted_df, method = 'spearman', use = 'complete.obs')

#make plot
corrplot(mydata.cor, method = 'circle', type = 'lower', insig='blank',
         addCoef.col ='black', number.cex = 0.8, diag=FALSE)

#set up the correlation value cutoff you want to use to make the list of highly correlated variables
hc <- findCorrelation(mydata.cor, cutoff = 0.8)

#sort the list of highlight correlated variables
hc = sort(hc)

#remove the correlated ones from the data frame. This will create what df for
predictors_final_list = extracted_df[,-c(hc)]

#cut out correlated from the raster stack, then save it
predictors_final <- subset(bio_layers_repro, names(predictors_final_list))

#names of rasters in the stack
bio_names <- names(predictors_final)

terra::writeRaster(predictors_final, './outputs/data_proc/present_final/predictors_final.tiff', filetype = 'GTiff',names = bio_names, overwrite=TRUE)

#and to read in if needed
predictors_final <- rast('./outputs/data_proc/present_final/predictors_final.tiff')

#next will be cropping each one for model training so that background extent is not too large

#will be done by breaking up the species file and making a prediction_final for each species
points_pp <- points_all_sp %>% filter(species == "Platanthera praeclara")
points_pl <- points_all_sp %>% filter(species == "Platanthera leucophaea")


#make copy for working with spatial. note this is redundant to some of the things in the 01 script
points_pp_spatial <- points_pp
points_pl_spatial <- points_pl


#turn points to Spatvector
points_pp_spatial <- vect(points_pp_spatial, crs = projection, geom=c("coords.x1", "coords.x2"))
points_pl_spatial <- vect(points_pl_spatial, crs = projection, geom=c("coords.x1", "coords.x2"))

# create circles with a radius of 250 km. This is one of those steps that will really be determined based on the species you are interested in.
pp_circles <- buffer(points_pp_spatial, 250000)
pl_circles <- buffer(points_pl_spatial, 250000)

# define the circles as polygons to dissolve after converting. Note: rgeos package is required to dissolve.
pp_poly <- aggregate(pp_circles)
pl_poly <- aggregate(pl_circles)

#crop the raster stack by this shape
pp_predictors <- crop(predictors_final, pp_poly)
pl_predictors <- crop(predictors_final, pl_poly)

ext <- ext(pp_predictors)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

pp_point_env_check <- ggplot() +
  geom_spatraster(data = pp_predictors[[1]])+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "white", size = 1.5, alpha = 0.75) +
  scale_fill_whitebox_c("Precipitation of\nWarmest Quarter", palette = "deep", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

ext <- ext(pl_predictors)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

pl_point_env_check <- ggplot() +
  geom_spatraster(data = pl_predictors[[1]])+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "white", size = 1.5, alpha = 0.75) +
  scale_fill_whitebox_c("Precipitation of\nWarmest Quarter", palette = "deep", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

env_point <- plot_grid(pp_point_env_check, pl_point_env_check)
env_point

ggsave(filename = "./outputs/occ_env_check.jpeg", plot = env_point, , width = 14, height = 14)

#now write final
terra::writeRaster(pp_predictors, './outputs/data_proc/present_final/pp_predictors_final.tiff', filetype = 'GTiff', overwrite=TRUE)
terra::writeRaster(pl_predictors, './outputs/data_proc/present_final/pl_predictors_final.tiff', filetype = 'GTiff', overwrite=TRUE)

#important note here: we will use the species specific predictors for Maxent model, but then using the predictors_final for predicting distribution

#next up is going to be future data. note that the tiff for each one has the name of years and SSP

#create list of env data
bio_files_future <- list.files(path = './data_raw/future', pattern = '*.tif', all.files = TRUE, full.names = TRUE, recursive = TRUE)
# 
#load in the rasters for the future. 12 files with 19 bioclim layers
bio_layers_future <- lapply(bio_files_future, function(i) {rast(i)})
# 
# #view names of the final predictor list
names(predictors_final)

#create subset to pull out of the list of rasters. this is slightly different than the nameing format in bio_names from above
subset_names <- c('bio18', 'bio02', 'bio03', 'bio05', 'bio08', 'bio17')

bio_layers_future_sub <- lapply(bio_layers_future, function(i) {subset(i, subset_names)})

#crop all layers to NA to save on disk/computational time, similar to line28
ext <- rast(xmin=-180, xmax=-45, ymin=20, ymax=85)
bio_layers_future_crop <- lapply(bio_layers_future_sub, function(i) {crop(i, ext)})  

#reproject seems to fail with lapply currently
bio_layers_future_repro <- lapply(bio_layers_future_crop, function(i) {project(i, projection, method="bilinear")})


#going to create the list of names from file list to name and output
future_file_name <- as.data.frame(bio_files_future)
future_file_name <- tidyr::separate(data = future_file_name, col = bio_files_future, into = c('1', '2', '3', 'SSP-year'), sep = "/")
future_file_name <- tidyr::separate(data = future_file_name, col = `SSP-year`, into = c('1', '2', '3','4','SSP', '6'), sep = "_")
names(bio_layers_future_repro) <- future_file_name$SSP

names(bio_layers_future_repro[[1]]) <- names(predictors_final_list)
names(bio_layers_future_repro[[2]]) <- names(predictors_final_list)
names(bio_layers_future_repro[[3]]) <- names(predictors_final_list)


#write rasters
terra::writeRaster(bio_layers_future_repro[[1]], filename=paste('./outputs/data_proc/future_final/', names(bio_layers_future_repro[1]), sep = ''), filetype = 'GTiff', overwrite = TRUE)
terra::writeRaster(bio_layers_future_repro[[2]], filename=paste('./outputs/data_proc/future_final/', names(bio_layers_future_repro[2]), sep = ''), filetype = 'GTiff', overwrite = TRUE)
terra::writeRaster(bio_layers_future_repro[[3]], filename=paste('./outputs/data_proc/future_final/', names(bio_layers_future_repro[3]), sep = ''), filetype = 'GTiff', overwrite = TRUE)
