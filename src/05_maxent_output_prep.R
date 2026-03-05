library(dismo)
library(tidyverse)
library(terra)
library(tidyterra)
library(cowplot)
library(rnaturalearthdata)
library(rnaturalearth)
library(sf)

sp_ls <- c("pp","pl")

#predict to NA present, and future. need to run other scripts first or jump to model import

#determine which model had the best AUC, note that first in sequence is 0
colnames(as.data.frame(pp_model@results))[max.col(as.data.frame(pp_model@results)[c("Test.AUC"),],ties.method="first")]
colnames(as.data.frame(pl_model@results))[max.col(as.data.frame(pl_model@results)[c("Test.AUC"),],ties.method="first")]



#subset MaxEntReplicates to just the best performing model
pp_model_best <- pp_model@models[[2]]
pl_model_best <- pl_model@models[[10]]

#save the best model for each species
saveRDS(pp_model_best, file = "./outputs/maxent/pp_best.rds")
saveRDS(pl_model_best, file = "./outputs/maxent/pl_best.rds")


#load in best model if needed
pp_model_best <- readRDS("./outputs/maxent/pp_best.rds")
pl_model_best <- readRDS("./outputs/maxent/pl_best.rds")

pp_predictors_final <- stack('./outputs/data_proc/present_final/pp_predictors_final.tiff')
pl_predictors_final <- stack('./outputs/data_proc/present_final/pl_predictors_final.tiff')

# #last, need to rename present day to match future
layer_names <- c('wc2_18', 'wc2_2', 'wc2_3', 'wc2_5', 'wc2_8', 'wc2_17')

pp_predictors_final <- setNames(pp_predictors_final, layer_names)
pl_predictors_final <- setNames(pl_predictors_final, layer_names)

for (i in sp_ls) {
#predict based on the model for present day
output_predict <- predict(get(paste(i,'_predictors_final', sep ='')), get(paste(i,'_model_best', sep ='')), progress='text')

#write the raster
terra::writeRaster(output_predict, filename=paste('./outputs/maxent/',i,'_present.tif', sep=''), filetype = 'GTiff', overwrite = TRUE)
}

#will then actually load in the predictors for later steps
pp_present_SDM <- raster('./outputs/maxent/pp_present.tif') 
pl_present_SDM <- raster('./outputs/maxent/pl_present.tif') 

#actual model plots
ext <- ext(pp_present_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

pp_maxent <- ggplot() +
  geom_spatraster(data = rast(pp_present_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

ext <- ext(pl_present_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

pl_maxent <- ggplot() +
  geom_spatraster(data = rast(pl_present_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

maxent <- plot_grid(pp_maxent, pl_maxent)
maxent

ggsave(filename = "./outputs/maxent_models.jpeg", plot = maxent, , width = 14, height = 14)

#NA distribution for both species needs to also be predicted for overlap calculations- maybe tweak background info for this later?
predictors_final <- setNames(predictors_final, layer_names)

for (i in sp_ls) {
  #predict based on the model for present day
  output_predict <- predict(predictors_final, get(paste(i,'_model_best', sep ='')), progress='text', na.rm = TRUE)
  
  #write the raster
  terra::writeRaster(output_predict, filename=paste('./outputs/maxent/',i,'_predicted.tif', sep=''), filetype = 'GTiff', overwrite = TRUE)
}

#will then actually load in the predictors for later steps
pp_predict_SDM <- raster('./outputs/maxent/pp_predicted.tif') 
pl_predict_SDM <- raster('./outputs/maxent/pl_predicted.tif') 

#actual model plots
ext <- ext(pp_predict_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

pp_maxent <- ggplot() +
  geom_spatraster(data = rast(pp_predict_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

ext <- ext(pl_predict_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

pl_maxent <- ggplot() +
  geom_spatraster(data = rast(pl_predict_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

maxent <- plot_grid(pp_maxent, pl_maxent)
maxent

ggsave(filename = "./outputs/maxent_NA_Predict.jpeg", plot = maxent, , width = 14, height = 14)


#next, predict for the future scenarios
#maybe nested loop for the 3 sps at a later date
ssp585 <- stack('./outputs/data_proc/future_final/ssp585')
ssp126 <- stack('./outputs/data_proc/future_final/ssp126')
ssp370 <- stack('./outputs/data_proc/future_final/ssp370')

ssp585 <- setNames(ssp585, layer_names)
ssp126 <- setNames(ssp126, layer_names)
ssp370 <- setNames(ssp370, layer_names)

for (i in sp_ls) {
#ssp585
output_predict5 <- predict(ssp585, get(paste(i,'_model_best', sep = '')), progress='text')
terra::writeRaster(output_predict5, filename=paste('./outputs/maxent/',i,'_585.tif', sep =''), filetype = 'GTiff')
#ssp370
output_predict5 <- predict(ssp370, get(paste(i,'_model_best', sep = '')), progress='text')
terra::writeRaster(output_predict5, filename=paste('./outputs/maxent/',i,'_370.tif', sep =''), filetype = 'GTiff')
#ssp370
output_predict5 <- predict(ssp126, get(paste(i,'_model_best', sep = '')), progress='text')
terra::writeRaster(output_predict5, filename=paste('./outputs/maxent/',i,'_126.tif', sep =''), filetype = 'GTiff')
}

#will then actually load in the predictors for later steps
pp_585_SDM <- raster('./outputs/maxent/pp_585.tif') 
pp_370_SDM <- raster('./outputs/maxent/pp_370.tif') 
pp_126_SDM <- raster('./outputs/maxent/pp_126.tif') 
pl_585_SDM <- raster('./outputs/maxent/pl_585.tif') 
pl_370_SDM <- raster('./outputs/maxent/pl_370.tif') 
pl_126_SDM <- raster('./outputs/maxent/pl_126.tif') 


#actual model plots
ext <- ext(pp_predict_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

pp_maxent126 <- ggplot() +
  geom_spatraster(data = rast(pp_126_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

pp_maxent370 <- ggplot() +
  geom_spatraster(data = rast(pp_370_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

pp_maxent585 <- ggplot() +
  geom_spatraster(data = rast(pp_585_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera praeclara")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

ext <- ext(pl_predict_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

pl_maxent126 <- ggplot() +
  geom_spatraster(data = rast(pl_126_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

pl_maxent370 <- ggplot() +
  geom_spatraster(data = rast(pl_370_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

pl_maxent585 <- ggplot() +
  geom_spatraster(data = rast(pl_585_SDM))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pl, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "bl_yl_rd", guide = "colourbar") +
  xlab("Longitude") +
  ylab("Latitude") +
  #labs(title = "Platanthera leucophaea")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

future_dist <- plot_grid(pp_maxent, pl_maxent, pp_maxent126, pl_maxent126, pp_maxent370,pl_maxent370, pp_maxent585, pl_maxent585, nrow = 4, labels = c("Present", "", "SSP126","", "SSP370","", "SSP585", ""))
future_dist

ggsave(filename = "./outputs/maxent_NA_Predict.jpeg", plot = future_dist, , width = 14, height = 20)
