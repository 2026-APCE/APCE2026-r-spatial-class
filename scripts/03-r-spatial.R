# course Advanced Population and Community Ecology (APCE) -  2025
# Spatial analysis in R
# Han Olff nov 2025


#--------------------------01 Set up the environment ----
# clear the working environment
rm(list = ls())
# run the setup script for user-defined functions and Google Sheets authentication
# use the full path to your setup file as you change your working directory to the location of your GIS data
source("D:/GitHub/2026-APCE/APCE2026-r-spatial-full/scripts/01-setup.R")

# set the working directory where your GIS data are located ./file.r
setwd("G:/Shared drives/_Org OlffLab/Teaching/APCE/_general/APCE2026GIS")

# set the projection library
sf_proj <- file.path(find.package("sf"), "proj")
Sys.setenv(PROJ_DATA = sf_proj, PROJ_LIB = sf_proj)

# load the different libraries
library(terra)       # for working with raster data (although it also deals with vector data)
library(tidyterra)   # for adding terra objects to ggplot
library(ggspatial)  # for scale bars
library(sf)          # for vector data objects
library(tidyverse)   # ggplot, dplyr etc
library(scales)      # for oob (out of bounds) scale
library(ggnewscale) # for using multiple color fill scales in ggplot
library(patchwork)  # for combining multiple ggplots in one panel plot

# load the vector data for the Serengeti ecosystem, ./ represent your working directory
# that you set earlier with setwd()
sf::st_layers("./_MyData/aoi1/2022_protected_areas/protected_areas.gpkg") # show which layers are in the geopackage
protected_areas<-terra::vect("./_MyData/aoi1/2022_protected_areas/protected_areas.gpkg",
                             layer="protected_areas_2022") # read protected area boundaries)

# Put the protected areas on a ggplot map
map1<- ggplot() +
  tidyterra::geom_spatvector(data=protected_areas)
map1

# read and add additional layers
sf::st_layers("./_MyData/aoi1/2022_rivers/rivers_hydrosheds.gpkg")
rivers<-terra::vect("./_MyData/aoi1/2022_rivers/rivers_hydrosheds.gpkg",
                    layer="rivers_hydrosheds")

 
map1 +
  tidyterra::geom_spatvector(data=rivers,
                           col="blue",linewidth=0.5) 

sf::st_layers("./_MyData/aoi1/lakes/lakes.gpkg")
lakes<-terra::vect("./_MyData/aoi1/lakes/lakes.gpkg",
                   layer="lakes")  
map1 +
  tidyterra::geom_spatvector(data=lakes,
                           fill="lightblue",linewidth=0.5)

                           

# read your study area - aoi1 and aoi2 !! check if this matches indeed the name of your area
studyarea1<-terra::vect("./_MyData/aoi1/aoi1_extent/aoi1_extent.shp")
studyarea2<-terra::vect("./_MyData/aoi2/00 aoi2_extent/aoi2_extent.shp")
# Data are in WGS 84 longitude/latitude coordinates (EPSG:4326).
# Project to WGS 84 / UTM zone 36S (EPSG:32736).
studyarea1_utm <- terra::project(studyarea1, "EPSG:32736")
studyarea2_utm <- terra::project(studyarea2, "EPSG:32736")
saExt1 <- terra::ext(studyarea1_utm)
saExt2 <- terra::ext(studyarea2_utm)
xlimits1 <- c(terra::xmin(saExt1), terra::xmax(saExt1))
ylimits1 <- c(terra::ymin(saExt1), terra::ymax(saExt1))
xlimits2 <- c(terra::xmin(saExt2), terra::xmax(saExt2))
ylimits2 <- c(terra::ymin(saExt2), terra::ymax(saExt2))

# load the raster data for the whole ecosystem
woodybiom_aoi1<-terra::rast("./_MyData/aoi1/2016_WoodyVegetation/TBA_gam_utm36S.tif")
elevation_aoi1<-terra::rast("./_MyData/aoi1/elevation/elevation_aoi1.tif")

# inspect the data 
class(protected_areas)
class(woodybiom_aoi1)
class(elevation_aoi1)
# plot the woody biomass map for aoi1
woody_map<-ggplot() +
  tidyterra::geom_spatraster(data=woodybiom_aoi1) +
  scale_fill_gradientn(colours=rev(terrain.colors(6)),
                       limits=c(0.77,6.55),
                       oob=squish,
                       name="TBA m2/ha") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=1, col="black") +
  tidyterra::geom_spatvector(data=studyarea1_utm,
                             fill=NA,linewidth=1,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="woody biomass 2016") +
  coord_sf(xlimits1,ylimits1,datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
woody_map  

# plot elevation map for aoi1
elevation_map<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi1) +
  scale_fill_gradientn(colours=terrain.colors(10),
                       limits=c(500,2100),
                       oob=squish,
                       name="meters") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=1, col="black") +
  tidyterra::geom_spatvector(data=studyarea1_utm,
                             fill=NA,linewidth=1,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="elevation") +
  coord_sf(xlimits1,ylimits1,datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
elevation_map  

# combine the maps with patchwork
all_maps<-woody_map +elevation_map +
  patchwork::plot_layout(ncol=2)
all_maps
ggsave("./figures/all_maps_wholeEcosystem.png", width = 18, height = 18, units = "cm",dpi=300)


#################################################################################
### explore your study area - aoi2 - , make a panel figure with multiple variables
#################################################################################

### create 250 random points in your study area
set.seed(123)
rpoints <- terra::spatSample(studyarea2, size = 250, 
                             method = "random")
rpoints_utm <- terra::project(rpoints, terra::crs(studyarea2_utm))

### load the raster layers for aoi2
# note woody biomass (response variable) is not on Earth Engine, but you can use the woody biomass map for aoi1
# and crop it the size of aoi2
woody_aoi2<-terra::crop(woodybiom_aoi1,saExt2) # crop to study area
# load the other layers from your _mydata/aoi2 folder
elevation_aoi2<-terra::rast("./_MyData/aoi2/01 elevation/elevation_aoi2.tif")
rainfall_aoi2<-terra::rast("./_MyData/aoi2/02 rainfall/rainfall2001_2016_aoi2.tif")
hills_aoi2<-terra::rast("./_MyData/aoi2/05 landform/hills_aoi2.tif")
hills_aoi2 <- terra::as.factor(hills_aoi2)
levels(hills_aoi2) <- data.frame(ID = c(0, 1), Landform = c("plains", "hills"))
valleys_aoi2<-terra::rast("./_MyData/aoi2/05 landform/valleys_aoi2.tif")
valleys_aoi2 <- terra::as.factor(valleys_aoi2)
levels(valleys_aoi2) <- data.frame(ID = c(0, 1), Landform = c("other", "valleys"))
sentinel2_aoi2<-terra::rast("./_MyData/aoi2/06 sentinel2RGB/S2_dec2016-feb2017_aoi2.tif")
firefreq_aoi2<-terra::rast("./_MyData/aoi2/07 fire/FireFreq_2001-2016_aoi2.tif")
yearlastburned_aoi2<-terra::rast("./_MyData/aoi2/07 fire/YearLastBurned_2001-2016_aoi2.tif")
cec_aoi2<-terra::rast("./_MyData/aoi2/09 soil/cec_aoi2.tif")
distance2river_aoi2<-terra::rast("./_MyData/aoi2/11 distance2river/distance2river_aoi2.tif")
cec_aoi2<-terra::rast("./_MyData/aoi2/09 soil/cec_aoi2.tif")
distance2river_aoi2<-terra::rast("./_MyData/aoi2/11 distance2river/distance2river_aoi2.tif")
core_protected_areas_aoi2<-terra::rast("./_MyData/aoi2/13 core_protected_areas/core_protected_areas.tif")
core_protected_areas_aoi2 <- terra::as.factor(core_protected_areas_aoi2)
levels(core_protected_areas_aoi2) <- data.frame(ID = c(0, 1), pa_type = c("non-core", "core"))


### plot the random points and all other layers for aoi2 in a separate plot and combine
# plot the points in ggplot
rpoints_map_aoi2<-ggplot() +
  tidyterra::geom_spatvector(data=rpoints_utm, size=0.5) +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="250 random points") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
rpoints_map_aoi2

# plot the woody biomass for the study area
woody_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=woody_aoi2) +
  scale_fill_gradientn(colours=rev(terrain.colors(6)),
                       limits=c(0.77,6.55),
                       oob=squish,
                       name="TBA/ha") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=1) +
  labs(title="woody biomass") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
woody_map_aoi2

# plot elevation map for the study area
elevation_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi2) +
  scale_fill_gradientn(colours=terrain.colors(6),
                       limits=c(1500,2100),
                       oob=squish,
                       name="meters") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="elevation") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
elevation_map_aoi2

# plot rainfall map for the study area with brown to green to blue scale
rainfall_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=rainfall_aoi2) +
  scale_fill_gradientn(colours = c("#8c5a2b", "#c9a45c", "#e8dfa0", "#a8d08d",
                                   "#4fb08a", "#2a8fb0", "#1f5fa0", "#14386e"),
                       limits = c(1000, 3000),
                       oob = squish,
                       name = "mm") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="rainfall") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
rainfall_map_aoi2

# plot hills map for the study area with hills as brown and plains as green
# do only use two discrete colors
hills_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=hills_aoi2) +
  scale_fill_manual(values = c("plains" = "green", "hills" = "brown"),
                    name = "Hills") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Hills") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
hills_map_aoi2

# plot valleys map with valleys as green and the rest as brown
valleys_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=valleys_aoi2) +
  scale_fill_manual(values = c("valleys" = "green", "other" = "brown"),
                    name = "Valleys") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Valleys") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
valleys_map_aoi2

# plot fire frequency map for the study area
# with color scale as green to yellow to red
firefreq_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=firefreq_aoi2) +
  scale_fill_gradientn(colours = c("green", "yellow", "red"),
                       limits = c(0, 16),
                       oob = squish,
                       name = "Fire Frequency") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Fire Frequency 2001-2016") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
firefreq_map_aoi2

# plot year of last fire map for the study area
# with color scale as red to yellow to green
year_since_last_fire_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=yearlastburned_aoi2) +
  scale_fill_gradientn(colours = c("blue", "green", "yellow", "red"),
                       limits = c(2001, 2016),
                       oob = squish,
                       name = "Year Last Burned") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Year Last Burned 2001-2016") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2) 
year_since_last_fire_map_aoi2


# map soil cation exchange capacity (CEC)
# check histogram of values to find a good scale
hist(cec_aoi2, maxcell = 1e5, main = "Soil Cation Exchange Capacity", xlab = "meq/100g")
# make the map
cec_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=cec_aoi2) +
  scale_fill_gradientn(colours=rev(terrain.colors(6)),
                       limits=c(150, 300),
                       oob=squish,
                       name="CEC meq/100g") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Soil Cation Exchange Capacity (CEC)") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
cec_map_aoi2

# map distance to river with blue is close, green is medium and red is far away
dist2river_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=distance2river_aoi2) +
  scale_fill_gradientn(colours = c("blue", "green", "red"),
                       limits = c(0, 20000),
                       oob = squish,
                       name = "Distance to River (m)") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Distance to River") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
dist2river_map_aoi2

# make a map of core protected areas with green for core protected areas and brown for the rest
# using core_protected_areas_aoi2
CoreProtectedAreas_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=core_protected_areas_aoi2) +
  scale_fill_manual(values = c("non-core" = "brown", "core" = "green"),
                    name = "Core Protected Areas") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5, col="white") +
  tidyterra::geom_spatvector(data=studyarea2_utm,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Core Protected Areas") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
CoreProtectedAreas_map_aoi2

# combine all above maps for aoi2 in a patchwork figure
all_maps_aoi2 <-  rpoints_map_aoi2 + woody_map_aoi2 + elevation_map_aoi2 + rainfall_map_aoi2 +
  hills_map_aoi2 + valleys_map_aoi2 + firefreq_map_aoi2 + year_since_last_fire_map_aoi2 +
  cec_map_aoi2 + dist2river_map_aoi2 + CoreProtectedAreas_map_aoi2 +
  patchwork::plot_layout(ncol=3)
all_maps_aoi2

ggsave("./figures/all_maps_aoi2.png", width = 297, height = 210, units = "mm",dpi=300)


#########################
# extract  the values of all raster layers in all_maps_aoi2 to the random points
elevation_points <- terra::extract(elevation_aoi2, rpoints_utm)
rainfall_points <- terra::extract(rainfall_aoi2, rpoints_utm)
hills_points <- terra::extract(hills_aoi2, rpoints_utm)
valleys_points <- terra::extract(valleys_aoi2, rpoints_utm)
valleys_points <- terra::extract(valleys_aoi2, rpoints_utm)
dist2river_points <- terra::extract(distance2river_aoi2, rpoints_utm)
coreprotectedareas_points <- terra::extract(core_protected_areas_aoi2, rpoints_utm)
cec_points <- terra::extract(cec_aoi2, rpoints_utm)
firefreq_points <- terra::extract(firefreq_aoi2, rpoints_utm)
woody_points <- terra::extract(woody_aoi2, rpoints_utm)

# merge the different variable into a single table
# use woody biomass as the last variable
# remove the [,2] part from the variable names and save as a tibble
pointdata <- cbind(elevation_points[,2], rainfall_points[,2], hills_points[,2], valleys_points[,2],
                   dist2river_points[,2], coreprotectedareas_points[,2], cec_points[,2],
                   firefreq_points[,2], woody_points[,2]) |> 
              as_tibble(pointdata)
names(pointdata) <- c("elevation", "rainfall", "hills", "valleys",
                    "distance2river", "core_protected_areas", "cec",
                    "FireFreq", "woody_tba")
pointdata <- pointdata[complete.cases(pointdata),]
write_csv(pointdata,"G:/Shared drives/_Org OlffLab/Teaching/APCE/_general/APCE2026GIS/_MyData/pointdata.csv")


#########################
# plot how woody cover is predicted by different variables
# Create a correlation panel plot
library(psych)
psych::pairs.panels(
  pointdata ,
  method = "pearson",     # Correlation method (use "spearman" for rank correlation)
  hist.col = "lightblue",  # Color for histograms
  density = TRUE,          # Add density plots
  ellipses = F,         # Add correlation ellipses
  lm = TRUE,                # Add linear regression lines
  stars=T
)

# make long format
names(pointdata)
pointdata_long<-pivot_longer(data=pointdata,
                             cols = elevation:FireFreq, # all except woody
                             names_to ="pred_var",
                             values_to = "pred_val")
pointdata_long

# panel plot
ggplot(data=pointdata_long, mapping=aes(x=pred_val,y=woody_tba,group=pred_var)) +
  geom_point() +
  geom_smooth() +
  ylim(0,40) +
  facet_wrap(~pred_var,scales="free") 

ggsave("./figures/woody_tba_vs_predictors.png", width = 297, height = 210, units = "mm",dpi=300)

# do a pca
# Load the vegan package
library(vegan)
# Perform PCA using the rda() function, but remove the response variable woody_tba from the analysis
# this explores the linear correlation structure of the predictor variables
pca_result <- vegan::rda(pointdata |> dplyr::select(-woody_tba),
                         scale = TRUE)
# Display a summary of the PCA
summary(pca_result)

# Plot the PCA
plot(pca_result, scaling = 2, type="n", xlab="",ylab="")  # Use scaling = 1 for distance preservation, scaling = 2 for correlations
# Add points for samples
points(pca_result, display = "sites", pch=pointdata$core_protected_areas+1, col = pointdata$hills+1, bg = "blue", cex = 1)
# Add arrows for variables
arrows(0, 0, scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
       length = 0.1, col = "red")
# Label the variables with arrows
text(scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
     labels = colnames(pointdata), col = "red", cex = 0.8, pos = 4)
# Add axis labels and a title
title(main = "PCA Biplot")
xlabel <- paste("PC1 (", round(pca_result$CA$eig[1] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
ylabel <- paste("PC2 (", round(pca_result$CA$eig[2] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
title(xlab=xlabel)
title(ylab=ylabel)
# add contours for woody cover
vegan::ordisurf(pca_result, pointdata$woody_tba, add = TRUE, col = "green4") 