#script to calculate raster level correlations in present and future scenarios
library(dismo)
library(tidyverse)
library(terra)
library(tidyterra)
library(cowplot)
library(rnaturalearthdata)
library(rnaturalearth)
library(sf)
library(corrplot)

##travis writing junk for demo

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

#will then actually load in the predictors for later steps
pp_present_SDM <- raster('./outputs/maxent/pp_present.tif') 
pl_present_SDM <- raster('./outputs/maxent/pl_present.tif') 
#will then actually load in the predictors for later steps
pp_predict_SDM <- raster('./outputs/maxent/pp_predicted.tif') 
pl_predict_SDM <- raster('./outputs/maxent/pl_predicted.tif')

#will then actually load in the predictors for later steps
pp_585_SDM <- raster('./outputs/maxent/pp_585.tif') 
pp_370_SDM <- raster('./outputs/maxent/pp_370.tif') 
pp_126_SDM <- raster('./outputs/maxent/pp_126.tif') 
pl_585_SDM <- raster('./outputs/maxent/pl_585.tif') 
pl_370_SDM <- raster('./outputs/maxent/pl_370.tif') 
pl_126_SDM <- raster('./outputs/maxent/pl_126.tif') 

#stack outputs
enms <- stack(pp_predict_SDM, pl_predict_SDM, pp_126_SDM, pp_370_SDM, pp_585_SDM, pl_126_SDM, pl_370_SDM, pl_585_SDM)

enm_names <- c("pp_predict","pl_predict","pp_126", "pp_370", "pp_585", "pl_126", "pl_370", "pl_585")

#calculate correlation
enm_corr <- layerStats(enms, 'pearson', na.rm=T)
corr_matrix <- enm_corr$'pearson correlation coefficient'

#add names
colnames(corr_matrix) <- enm_names
rownames(corr_matrix) <- enm_names

#visualize
corrplot(corr_matrix, method="number")


#next is to visualize the differences in the rasters in present and future.
dif_present <- pp_predict_SDM - pl_predict_SDM
dif_126 <- pp_126_SDM - pl_126_SDM
dif_370 <- pp_370_SDM - pl_370_SDM
dif_585 <- pp_585_SDM - pl_585_SDM

#from old code -saving for scale work later
#compare$diff_discrete <- cut(compare$diff,
#                      breaks = c(-1, -0.25,-0.05, 0.05, 0.25, 1),
#                      labels = c("more_pl","less_pl", "equal","less_pp", "more_pp"))

ext <- ext(pp_predict_SDM)
xmin <- ext[1]
xmax <- ext[2]
ymin <- ext[3]
ymax <- ext[4]

dif_present_m <- ggplot() +
  geom_spatraster(data = rast(dif_present))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "pi_y_g", guide = "colourbar", breaks = c(-0.75,0,0.75), labels = c("more_pl", "equal", "more_pp"))+
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "Present")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

dif_126 <- ggplot() +
  geom_spatraster(data = rast(dif_126))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "pi_y_g", guide = "colourbar", breaks = c(-0.75,0,0.75), labels = c("more_pl", "equal", "more_pp"))+
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "SSP126")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

dif_370 <- ggplot() +
  geom_spatraster(data = rast(dif_370))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "pi_y_g", guide = "colourbar", breaks = c(-0.75,0,0.75), labels = c("more_pl", "equal", "more_pp"))+
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "SSP370")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

dif_585 <- ggplot() +
  geom_spatraster(data = rast(dif_585))+
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  #geom_point(data = points_pp, aes(x = coords.x1, y = coords.x2), color = "black", size = 1.5, alpha = 0.5) +
  scale_fill_whitebox_c("ENM Value", palette = "pi_y_g", guide = "colourbar", breaks = c(-0.75,0,0.75), labels = c("more_pl", "equal", "more_pp"))+
  xlab("Longitude") +
  ylab("Latitude") +
  labs(title = "SSP585")+
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax)) +
  theme_classic(base_size = 12)+
  theme(plot.title=element_text(face="italic"))

plot_futures <- plot_grid(dif_present_m, dif_126, dif_370, dif_585, ncol = 2)

plot_futures

ggsave("./outputs/compare_enm.jpeg", plot = plot_futures, 
       width = 16, height = 10, dpi = 600)