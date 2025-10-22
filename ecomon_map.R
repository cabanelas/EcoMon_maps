################################################################################
#############    ---    EcoMon NES MAPS    ---     #############################
################################################################################
## by: Alexandra Cabanelas 
################################################################################
# created summer 2023, rewrote summer 2024 post rgdal obsolete, updated Oct 2025
# Purpose: Create maps for NES 4 regions - EcoMon sampling zones

# there are more map plots in the EcoMon folder in the 
# 01_ecomon_preprocess.R

## ------------------------------------------ ##
#            Packages -----
## ------------------------------------------ ##
library(ggOceanMaps)
library(tidyverse)
library(sf)
library(ggthemes)
library(marmap)
library(rnaturalearth)
#remotes::install_github("ropensci/rnaturalearthhires")
library(rnaturalearthhires) # high res data for the rnaturalearth pack
library(ggnewscale)
library(ggspatial)
library(cowplot)
#install.packages("usmap")
library(usmap)
library(maps) #required for map_data
library(plotly)

# obsolete
#library(ggOceanMapsData) obsolete
#library(rgdal) #obsolete

## ------------------------------------------ ##
#          Shapefile Data -----
## ------------------------------------------ ##
ecomap <- st_read("raw/EcomonStrata_v4b.shp") #shapefile included in EcoMon data
#readOGR("raw/EcomonStrata_v4b.shp") #sp file type instead of sf

## ------------------------------------------ ##
#          Tidy Data -----
## ------------------------------------------ ##
# set Coordinate Reference System CRS
st_crs(ecomap) <- 4326
# convert to sf 
ecomap_sf <- st_as_sf(ecomap, wkt = "geom", crs = 4326)

ecomap_sf <- ecomap_sf %>%
  # select regions
  filter(Region %in% c("MAB", "SNE", "GB", "GOM"),
         # remove off shelf 
         Type != "OFF") %>%
  # organize regions from N to S
  mutate(Region = factor(Region, levels = c("GOM", "GB", "SNE", "MAB")))

## ------------------------------------------ ##
#            Load Base Maps -----
## ------------------------------------------ ##
# load map of US and Canadian states/provinces
us <- ne_states(country = c("united states of america","canada"), 
                returnclass = "sf") #plot(st_geometry(us))

# load map of US and Canadian country border only
#usa <- ne_countries(country = c("united states of america",
#                                "canada"), 
#                    returnclass = "sf")

# load map of North American, country borders only 
usa <- ne_countries(continent = c("North America", 
                                  "Central America", 
                                  "South America"), 
                    returnclass = "sf")

#usa <- st_as_sf(maps::map("state", fill=TRUE, plot =FALSE))
us1 <- map_data("world")

# download and process the bathymetry data
bathy <- getNOAA.bathy(lon1 = -81, lon2 = -62, 
                       lat1 = 24, lat2 = 49, 
                       resolution = 4)
bathy_df <- fortify.bathy(bathy)
bat_xyz <- as.xyz(bathy)

## ------------------------------------------ ##
#            Maps -----
## ------------------------------------------ ##
####  --- COLORS ------ ####
# define custom colors for the regions
custom_colors <- c("MAB" = "#1b9e77", #"#ff7f00"
                   "SNE" = "#d95f02", #"#e31a1c" 
                   "GB" = "#7570b3", #"#33a02c"
                   "GOM" = "#e7298a") #"#1f78b4"
## ------------------------------------------ ##

autoplot.bathy(bathy, geom=c("r", "c"), size=0.1) + 
  scale_fill_etopo() 

#quick map
qmap(ecomap)
## ------------------------------------------ ##

# --- 1) greyscale map of NES regions, no bathy, grey land -----
(main_map <- basemap(ecomap_sf, 
        land.col = "#c0c0c0", #"#f0ffff"
        land.border.col = "black",
        limits = c(-78, -65, 34, 45)
        ) +
  ggspatial::annotation_spatial(ecomap_sf, aes(fill = Region)) + 
  coord_sf(expand = FALSE, xlim = c(-78, -65), ylim = c(34, 45)) + # required to keep the limits 
  #scale_fill_grey
  scale_fill_manual(
                  #name = "Regions",  
                  values = c("GOM" = "gray20", 
                             "GB" = "gray80", 
                             "SNE" = "gray60", 
                             "MAB" = "gray40"),
                  labels = c("GOM" = "Gulf of Maine", 
                             "GB" = "Georges Bank", 
                             "SNE" = "Southern New England",
                             "MAB" = "Mid-Atlantic Bight")) +
  theme_bw() +
  #ggthemes::theme_map() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    legend.position = c(0.70, 0.35),
    legend.background = element_blank(),
    legend.text = element_text(size = 15),
    legend.title = element_blank(),
    legend.key.size = unit(1.5, "lines"), 
    axis.text = element_text(size = 16, color ='black' ),
    axis.ticks = element_line(linewidth = 0.5),
    axis.title = element_blank()
  ) +
  annotation_north_arrow(location = "br", which_north = "true", 
                         pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
                         style = north_arrow_nautical) + #north_arrow_fancy_orienteering
  #annotation_scale(location = "bl", width_hint = 0.5) +
  scale_x_continuous(breaks = c(-75, -70, -65)) +  
  scale_y_continuous(breaks = c(36, 38, 40, 42, 44))   
)

# --- add inset
# define bounding box for the main map area
bbox <- st_as_sfc(st_bbox(ecomap_sf))

# inset map
(inset_map <- ggplot() +
  geom_sf(data = usa, fill = "#c0c0c0", color = "black") +  # Eastern US map
  geom_sf(data = bbox, fill = NA, color = "black", linewidth = 1.2) + #bbox around main map area
  coord_sf(xlim = c(-100, -60), ylim = c(15, 55), expand = FALSE) +  
  theme_void() +  # theme_void = no axis text or titles
  theme(
    panel.background = element_rect(fill = "white"), 
    plot.background = element_rect(fill = "white"),   
    panel.border = element_rect(color = "black", fill = NA) #border around panel
  )
)
# main map + inset map
ggdraw() +
  draw_plot(main_map) +
  draw_plot(inset_map, x = 0.20, y = 0.72, width = 0.25, height = 0.25)

(RRmap <- ggdraw() +
  draw_plot(main_map) +
  draw_plot(inset_map, x = 0.20, y = 0.72, width = 0.25, height = 0.25)
  # x = 0.50, y = 0.2, width = 0.3, height = 0.3
)
#ggsave("RR_NES_map.png", RRmap, width = 8, height = 8, dpi = 300, bg = "white")

# --- 1a) different inset map -----
inset_map2 <- basemap(ecomap_sf, 
        #land.col = "#c0c0c0", #"#f0ffff"
        land.border.col = "black",
        limits = c(-95, -60, 15, 55)) +
  #theme_bw() +
  theme_void() +
  #ggthemes::theme_map() +
  theme(
    #panel.background = element_rect(fill = "white", color = NA),  
    #plot.background = element_rect(fill = "white", color = NA),  
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank()) +   
  geom_sf(data = bbox, fill = NA, color = "red", linewidth = 1.5) 

# main map + inset map 
ggdraw() +
  draw_plot(main_map) +
  draw_plot(inset_map2, x = 0.20, y = 0.68, width = 0.3, height = 0.3) 
## ------------------------------------------ ##

# --- 2) colored regions, bathymetry, grey US land -----
ggOceanMaps::basemap(bathymetry = T, 
                     limits = c(-78, -65, 34, 46),
                     bathy.style = "rcb",
                     grid.col = NA) +
  new_scale_fill() +
  geom_sf(data = ecomap_sf, aes(fill = Region), 
          color = "black", 
          size = 0.5, alpha = 0.5) + 
  ggspatial::annotation_scale(location = "br") + 
  ggspatial::annotation_north_arrow(location = "tr", which_north = "true") 

# --- 2a) greyscale bathymetry -----
ggOceanMaps::basemap(bathymetry = T, 
                     limits = c(-78, -65, 34, 46),
                     bathy.style = "rcg",
                     grid.col = NA) +
  new_scale_fill() +
  geom_sf(data = ecomap_sf, aes(fill = Region), 
          color = "black", 
          size = 0.5, alpha = 0.5) + 
  ggspatial::annotation_scale(location = "br") + 
  ggspatial::annotation_north_arrow(location = "tr", which_north = "true") 
## ------------------------------------------ ##

# --- 3) white background, greyscale regions ----- ugly
ggplot() +
  borders("world", colour = "black", fill = "white") + 
  ggspatial::annotation_spatial(ecomap_sf, aes(fill = Region)) + 
  coord_sf(xlim = c(-78, -65), ylim = c(34, 46)) + 
  #scale_fill_grey
  scale_fill_manual(
    #name = Regions,  
    values = c("GOM" = "gray20", 
               "GB" = "gray80", 
               "SNE" = "gray60", 
               "MAB" = "gray40"),
    labels = c("GOM" = "Gulf of Maine", 
               "GB" = "Georges Bank", 
               "SNE" = "Southern New England",
               "MAB" = "Mid-Atlantic Bight")) +
  theme_bw() + #ggthemes::theme_map() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    legend.position = c(0.70, 0.18),
    legend.background = element_blank(),
    legend.text = element_text(size = 15),
    legend.title = element_blank(),
    legend.key.size = unit(1.5, "lines"), 
    axis.text = element_text(size = 16, color ='black' ),
    axis.ticks = element_line(size = 0.5),
    axis.title = element_blank()
  ) +
  annotation_north_arrow(location = "tl", which_north = "true", 
                         pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
                         style = north_arrow_fancy_orienteering) 
#annotation_scale(location = "bl", width_hint = 0.5)
## ------------------------------------------ ##

# --- 4) plain, just greyscal regions outline -----
# No continental/land map; no bathymetry 
ggplot() + 
  geom_sf(data = ecomap_sf, aes(fill = Region), color = "black") +
  scale_fill_grey(name = "Regions", 
                  labels = c("GB" = "Georges Bank", 
                             "GOM" = "Gulf of Maine", 
                             "MAB" = "Mid-Atlantic Bight", 
                             "SNE" = "Southern New England")) +
  coord_sf(expand = FALSE) + 
  theme_map() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    legend.position = c(0.75, 0.15), 
    #legend.background = element_rect(fill = "white", color = "black"),
    axis.text = element_text(size = 12), 
    axis.ticks = element_line(size = 0.5)
  ) 

# --- 4a) w strata numbers 
basemap(data = ecomap_sf, bathymetry = FALSE) +
  geom_sf(data = ecomap_sf, aes(color = Region), fill = NA, linewidth = 0.9) +
  geom_sf_text(data = ecomap_sf, aes(label = Name), size = 3) + 
  theme_map()
## ------------------------------------------ ##

# --- 5) dark US land no state borders, greyscale regions, no bathy -----
ggplot() +
  borders("world", colour = "gray85", fill = "#575151") + 
  geom_sf(data = ecomap_sf, aes(fill = Region), 
          size = 1) +    
  scale_fill_grey(name = "Regions", 
                  labels = c("GB" = "Georges Bank", 
                             "GOM" = "Gulf of Maine", 
                             "MAB" = "Mid-Atlantic Bight", 
                             "SNE" = "Southern New England")) +
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +     
  theme_tufte() + #theme_minimal() +
  labs(x = "lon",
       y = "lat")
## ------------------------------------------ ##

# --- 6) grey US land no state borders, blue region outline, no bathy -----
ggplot() +
  borders("world", color = "gray85", fill = "gray80") + # base world map
  geom_sf(data = ecomap_sf, color = "blue", size = 1) + # add polygons
  coord_sf(xlim = c(-84, -63), ylim = c(32, 48)) +     
  theme_minimal() +
  labs(x = "lon",
       y = "lat") +
  theme_classic()

# --- 6a) dark US land no state borders, blue region outline, no bathy -----
ggplot() +
  borders("world", colour = "gray85", fill = "#575151") + 
  geom_sf(data = ecomap_sf, color = "blue", fill = "transparent", size = 1) +   
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +     
  theme_tufte() + #theme_minimal() +
  labs(x = "lon",
       y = "lat")

# --- 6b) dark US land no state borders, color region outline, no bathy -----
ggplot() +
  borders("world", colour = "gray85", fill = "#575151") + 
  geom_sf(data = ecomap_sf, aes(color = Region), fill = "transparent", size = 1) +   
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +    
  theme_tufte() + #theme_minimal() + #theme_map() +
  labs(x = "lon",
       y = "lat")

# --- 6c) dark US land no state borders, colored regions, no bathy -----
ggplot() +
  borders("world", colour = "gray85", fill = "#575151") +
  geom_sf(data = ecomap_sf, aes(fill = Region), 
          color = "black", size = 0.5, alpha = 0.5) +    
  scale_fill_manual(values = custom_colors, name = "Region") + 
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +     
  theme_tufte()
## ------------------------------------------ ##

# --- remove the coastal strata type
ecomap_sf_noC <- ecomap_sf %>% 
  filter(Type != "C")
#doesnt make plotting difference to remove BANK 

# --- 6d) same as 6c but with C type removed -----
ggplot() +
  borders("world", colour = "gray85", fill = "#575151") + 
  geom_sf(data = ecomap_sf_noC, aes(fill = Region), 
          color = "black", size = 0.5, alpha = 0.5) +   
  scale_fill_manual(values = custom_colors, name = "Region") + 
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +     
  theme_tufte()
## ------------------------------------------ ##

# --- 7) light color US states, colored regions, bathymetry -----
ggplot() +
  geom_tile(data = bat_xyz, aes(x = V1, y = V2, fill = V3)) +
  geom_sf(data = us) +
  #geom_contour(data = bat_xyz, 
  #             aes(x = V1, y = V2, z = V3),
  #             binwidth = 100, color = "grey85", size = 0.1) +
  guides(fill = guide_legend(title = "Depth(m)")) +
  new_scale_fill() +
  geom_sf(data = ecomap_sf, aes(fill = Region), 
          color = "black", 
          size = 0.5, alpha = 0.5) +
  scale_fill_manual(values = custom_colors) +
  coord_sf(xlim = c(-80, -64), 
           ylim = c(34, 45))

# --- 7a) no region color fill, just color region outline -----
ggplot() +
  geom_sf(data = us) +
  geom_tile(data = bat_xyz, aes(x = V1, y = V2, fill = V3)) +
  geom_sf(data = us)+
  geom_sf(data = ecomap_sf_noC, aes(color = Region), 
          fill = "transparent", 
          size = 0.5, alpha = 0.5) +
  coord_sf(xlim = c(-80, -64), 
           ylim = c(34, 45))
## ------------------------------------------ ##

# --- attempting to add bathymetry lines
bathy_levels <- c(-25, -50, -150, -250, -350)
bathy_linewidths <- c(1, 1, 1, 1, 1)
bathy_linetypes <- c(3, 1, 3, 1, 3)

# --- 8) plot with bathymetry contours and region polygons -----
ggplot() +
  # add bathymetry contours with custom properties
  geom_contour(data = bathy_df, aes(x = x, 
                                    y = y,
                                    z = z, 
                                    linetype = factor(..level..), 
                                    linewidth = factor(..level..)),
               color = 'darkgray', breaks = bathy_levels) +
  # custom scales for linewidth and linetype
  scale_linewidth_manual(values = bathy_linewidths) +
  scale_linetype_manual(values = bathy_linetypes) +
  # base world map
  borders("world", colour = "gray85", fill = "#575151") +
  # add polygons with region fill and black borders
  geom_sf(data = ecomap_sf_noC, aes(fill = Region), color = "black", size = 0.5, alpha = 0.5) +
  scale_fill_manual(values = custom_colors, name = "Region") +
  # set map limits
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +
  theme_tufte() +
  theme(legend.position = "right", legend.box = "vertical") +
  guides(linetype = guide_legend(title = "Depth [m]"), linewidth = "none")
## ------------------------------------------ ##

####################################################################
## ------------------------------------------ ##
# --- other inset options
(inset_map3 <- ggplot() +
borders("world", colour = "gray85", fill = "#575151") + # Base world map
  coord_sf(xlim = c(-100, -50), ylim = c(20, 60)) +     # Set limits for the inset map
  theme_void() + 
  theme(panel.background = element_rect(fill = "white")))

ggplot() +
  geom_sf(data = us, fill = "#c0c0c0", color = NA) + #no borders for US states
  geom_sf(data = bbox, fill = NA, color = "red", linewidth = 2) + #bbox around main map area
  coord_sf(xlim = c(-90, -60), ylim = c(25, 55), expand = FALSE) + # adjust limits to zoom out
  theme_void() +
  theme(
    panel.border = element_rect(color = "black", fill = NA)
  )
## ------------------------------------------ ##

####################################################################
## ------------------------------------------ ##
#            OTHER APPROACH -----
## ------------------------------------------ ##
## ------------------------------------------ ##
#            Data -----
## ------------------------------------------ ##
# Region:
#       MAB = Mid-Atlantic Bight
#       SNE = Southern New England
#       GB = Georges Bank
#       GOM = Gulf of Maine
#       NS = Scotian Shelf (Nova Scotia)
#       CC = Carolina Capes (North Carolina)
#       SC/GA = South Carolina / Georgia
#       EF = East Florida

shapefile1 <- st_read("raw/EcomonStrata_v4.shp")
shapefile2 <- st_read("raw/EcomonStrata_v4b.shp")

# Set CRS (WGS84) 
shapefile1 <- st_set_crs(shapefile1, 4326)
shapefile2 <- st_set_crs(shapefile2, 4326)

# Fix the geometry issues
#terra::vect(shapefile1)
shapefile1 <- sf::st_make_valid(shapefile1)
shapefile2 <- sf::st_make_valid(shapefile2)

# Merge the two shapefiles
merged_shapefile <- rbind(shapefile1, shapefile2)
merged_shapefile2 <- merged_shapefile %>% filter(Region == "MAB" |
                                                   Region == "SNE" |
                                                   Region == "GB" |
                                                   Region == "GOM")

## ------------------------------------------ ##
#            OTHER APPROACH - PLOTS -----
## ------------------------------------------ ##
ggplot() +
  geom_raster(data = bathy_df, aes(x = x, y = y, fill = z), alpha = 0.5) +
  scale_fill_gradient(low = "blue", high = "white", name = "Depth (m)") +
  new_scale_fill() +
  geom_sf(data = us, fill = "grey", color = "black", alpha = 0.5) +
  #geom_sf(data = shapefile1, aes(fill = Region), alpha = 0.5) +
  geom_sf(data = shapefile2, aes(fill = Region), alpha = 0.5) +
  coord_sf(xlim = c(-80, -62), ylim = c(34, 48)) +
  theme_minimal() +
  scale_fill_viridis_d(name = "Region")
## ------------------------------------------ ##

#basemap(ecomap_sf, land.col = "white", land.border.col = "black") + 
ggplot() +
  geom_map(data=us1, map=us1,aes(long, lat, map_id=region)) +
  #geom_sf(data = state_boundaries_sf, fill = NA, color = "black") + 
  geom_sf(data = ecomap_sf, aes(fill = Region), color = "black") +
  #coord_sf(expand = FALSE) + # required to keep the limits 
  scale_fill_manual(
    values = c("GOM" = "gray20", 
               "GB" = "gray80", 
               "SNE" = "gray60", 
               "MAB" = "gray40"),
    labels = c("GOM" = "Gulf of Maine", 
               "GB" = "Georges Bank", 
               "SNE" = "Southern New England",
               "MAB" = "Mid-Atlantic Bight")
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    legend.position = c(0.70, 0.18),
    legend.background = element_blank(),  # remove legend background box
    legend.text = element_text(size = 15),
    legend.title = element_blank(),
    legend.key.size = unit(1.5, "lines"), 
    legend.key = element_blank(),  # remove box around legend keys
    axis.text = element_text(size = 16, color = 'black'),
    axis.ticks = element_line(size = 0.5),
    axis.title = element_blank()
  ) +
  annotation_north_arrow(location = "tl", which_north = "true", 
                         pad_x = unit(0.5, "cm"), pad_y = unit(0.5, "cm"),
                         style = north_arrow_fancy_orienteering) +
  annotation_scale(location = "bl", width_hint = 0.5) +
  coord_sf(xlim = c(-80, -63), ylim = c(32, 48))
## ------------------------------------------ ##
## ------------------------------------------ ##

# --- plot EcoMon sampled stations in SNE -----
# load data
zpSNE <- read_csv("raw/EcoMon_Plankton_Data_v3_10_wStrataMeta.csv") %>%
  filter(Region == "SNE")

# plot
basemap(data = zpSNE, bathymetry = TRUE) +
  # can add limits = c(-80, -68, 29, 46) to see entire NES 
  geom_point(data = transform_coord(zpSNE),
             aes(x = lon, y = lat),
             color= "red")

zpSNE1 <- dist2land(zpSNE, verbose = FALSE)
#takes a long time
qmap(zpSNE1, color = ldist) +
  scale_color_viridis_c()

## ------------------------------------------ ##
#            # Interactive maps -----
## ------------------------------------------ ##
ecomap_valid <- st_make_valid(ecomap_sf)
ecomap_centroids <- st_centroid(ecomap_valid)
#ecomap_centroids <- st_point_on_surface(ecomap_valid)

p <- ggplot() +
  #borders("world", colour = "gray85", fill = "gray80") +
  geom_sf(data = us) +
  geom_sf(data = ecomap_sf, fill = "lightblue", color = "blue", alpha = 0.5) +
  geom_sf(data = ecomap_centroids, 
          aes(text = paste(
            "<br>Region:", Region,
            "<br>Type:", Type,
            "<br>Strata Number:", Name,
            "<br>Num of Strata:", NumofSta
          )),
          color = "transparent", size = 3) +  # invisible points
  coord_sf(xlim = c(-78, -67), ylim = c(35, 45), expand = FALSE) +
  #theme_minimal() +
  labs(x = "Longitude", y = "Latitude") 

ggplotly(p, tooltip = "text")

## ------------------------------------------ ##

library(raster)
library(oce)
bathymetry <- raster("raw/GEBCO_27_Jul_2024/gebco_2024_n49.0_s35.0_w-81.0_e-61.0.tif")
bathymetry <- aggregate(bathymetry, fact = 2) # Adjust 'fact' to control the level of downsampling
bathy_df <- as.data.frame(bathymetry, xy = TRUE)
colnames(bathy_df) <- c("Longitude", "Latitude", "Depth")

ggplot() +
  #borders("world", colour = "gray85", fill = "#575151") +
  # bathymetry (continuous fill)
  geom_raster(data = bathy_df,
              aes(x = Longitude, y = Latitude, fill = Depth),
              alpha = 0.5) +
  #scale_fill_viridis_c(name = "Depth (m)", option = "C", direction = 1) +
  scale_fill_gradientn(colors = oce::oce.colorsPalette(120)) +
  borders("world", colour = "gray85", fill = "#575151") +
  ggnewscale::new_scale_fill() +   # <-- start a new fill scale
  # polygons (discrete fill)
  geom_sf(data = ecomap_valid, aes(fill = Region),
          color = "black", linewidth = 0.5, alpha = 0.5) +
  scale_fill_brewer(name = "Region", palette = "Set2") +
  coord_sf(xlim = c(-78, -64), ylim = c(35, 45), expand = FALSE) +
  theme_minimal()

####################################################################
## ------------------------------------------ ##
#            # END -----
## ------------------------------------------ ##
####################################################################
####################################################################
