#make sure you install gbif from GitHub and not using the one on CRAN
#remotes::install_github("ropensci/rgbif")

library(rnaturalearthdata)
library(rnaturalearth)
library(dismo)
library(maps)
library(mapproj)
library(ggthemes)
library(sf)
library(tidyverse)

#pulling in data from Travers lab
#removed one point which was way north and added a missing "."
wpfo_df <- read.csv("./data_raw/wpfo.csv")
epfo_df <- read.csv("./data_raw/epfo.csv")

wpfo_df <- wpfo_df %>%
  dplyr::select(species,infraspecificEpithet, decimalLongitude, decimalLatitude, year, coordinateUncertaintyInMeters)

#note: intraspecificEpithet, individualCount, family, taxonRank missing from this one
epfo_df <- epfo_df %>%
  dplyr::select(species, decimalLongitude, decimalLatitude, year, coordinateUncertaintyInMeters)

#remove records without coordinates, or really uncertain coordinates
wpfo_df <- wpfo_df %>%
  #filter(!is.na(decimalLongitude), !is.na(decimalLatitude), year >= 1960) %>%
  filter(!is.na(decimalLongitude), !is.na(decimalLatitude)) %>%
  filter(coordinateUncertaintyInMeters < 5000  | is.na(coordinateUncertaintyInMeters)) 

epfo_df <- epfo_df %>%
  #filter(!is.na(decimalLongitude), !is.na(decimalLatitude), year >= 1960) %>%
  filter(!is.na(decimalLongitude), !is.na(decimalLatitude)) %>%
  filter(coordinateUncertaintyInMeters < 5000  | is.na(coordinateUncertaintyInMeters)) 



#reproject points to albers equal area

#set project projection
projection <- "ESRI:102008"

points_spatial_wpfo <- wpfo_df
coordinates(points_spatial_wpfo) <- ~decimalLongitude+decimalLatitude
projection(points_spatial_wpfo) <- CRS('+proj=longlat +datum=WGS84')
points_spatial_wpfo <- spTransform(points_spatial_wpfo, projection)

points_spatial_epfo <- epfo_df
coordinates(points_spatial_epfo) <- ~decimalLongitude+decimalLatitude
projection(points_spatial_epfo) <- CRS('+proj=longlat +datum=WGS84')
points_spatial_epfo <- spTransform(points_spatial_epfo, projection)

#next up is correcting for sampling bias
r <- raster(points_spatial_epfo)
r2 <- raster(points_spatial_wpfo)

# set the resolution of the cells t 2. kilo meters
res(r) <- 2500
res(r2) <- 2500

# expand (extend the extent) of the RasterLayer a little.
r <- extend(r, extent(r)+10000)
r2 <- extend(r2, extent(r2)+10000)

# sample random points for each species
points_spatial_dfwpfo <- as.data.frame(points_spatial_wpfo)
coordinates(points_spatial_dfwpfo) <- ~coords.x1+coords.x2
projection(points_spatial_dfwpfo) <- CRS(projection)
points_spatial_dfepfo <- as.data.frame(points_spatial_epfo)
coordinates(points_spatial_dfepfo) <- ~coords.x1+coords.x2
projection(points_spatial_dfepfo) <- CRS(projection)

#only sampling one per grid
epfo_final <- gridSample(points_spatial_dfepfo, r, n=1)
wpfo_final <- gridSample(points_spatial_dfwpfo, r2, n=1)


#combine then all after adding species designation
wpfo_final_df <- as.data.frame(wpfo_final)
wpfo_final_df$species <- "Platanthera praeclara"
epfo_final_df <- as.data.frame(epfo_final)
epfo_final_df$species <- "Platanthera leucophaea"

final_points_df <- rbind(wpfo_final_df, epfo_final_df)


#tally point count
point_count <- final_points_df %>%
  group_by(species) %>%
  tally()

#write table of points used count and the input data
write.csv(point_count, file="./data_clean/point_count.csv", row.names = FALSE)
write.csv(final_points_df, file="./data_clean/cleaned_points.csv", row.names = FALSE)

#make plot to check points

n_am <- ne_states(country = c("United States of America", "Canada"), returnclass = "sf")
n_am_repro <- st_transform(n_am, projection)

#take reprojected points_final and make a dataframe

points_figure <- 
  ggplot() +
  geom_sf(data=n_am_repro, color = "black", fill = "white", alpha=0) +
  geom_point(data = final_points_df, aes(x = coords.x1, y = coords.x2, color = species), size = 1.5, alpha = 0.75) +
  scale_colour_manual(values = c("gold", "lightgreen")) +
  facet_wrap(~species, nrow=2)+
  xlab("Longitude") +
  ylab("Latitude") +
  ylim(-700471, 1736542)+
  scale_x_continuous(limits = c(-1530000, 1300000), breaks = seq(-140, -60, by = 20)) +
  theme_classic(base_size = 15) + #base font size
  theme(legend.position = "none", strip.text = element_text(face = "italic"))
points_figure

ggsave(filename = "./outputs/occ_points.jpeg", plot = points_figure, , width = 14, height = 14)
