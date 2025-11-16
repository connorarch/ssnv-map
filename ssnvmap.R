library(tidyverse)
library(tmap)
library(sf)
library(spData)
library(spDataLarge) #https://github.com/Nowosad/spDataLarge
library(raster)
library(terra)
library(grid)

#load dem
west_dem <- rast("dem90_hf.tif")

#set region bounding
us_states

#filter for states
ssnvreg <- us_states %>%
  filter(NAME %in% c('Nevada', 'California', 'Arizona', 'Utah'))

#transform
ssnvreg <-  st_transform(ssnvreg, crs(west_dem))

#set bounding box
region <- st_bbox(c(xmin = -2250000, xmax = -1600000, ymin = 1400000, 
                    ymax = 2100000), crs = st_crs(ssnvreg)) %>% 
  st_as_sfc()

#crop and mask to bounding box
dem_crop <- crop(west_dem, vect(region))
dem_mask <- mask(dem_crop, vect(region))
dem_mask1 <- dem_mask

#high elevation mask
dem_high_elev <- dem_mask1
dem_high_elev[dem_high_elev < 3000] <- NA


#map DEM

rast <- tm_shape(dem_mask, bbox = region) +
  tm_raster(col.scale = tm_scale_continuous(values = "brewer.greys"),
            col.legend = tm_legend("Elevation (m)")) +
  tm_shape(dem_high_elev) +
  tm_raster(
    palette = "red",            # Use a solid red color for that single break range
    breaks = c(3000, 3500, 4407),
    col_alpha = 0.7,
    col.legend = tm_legend_hide(),        # Hide this legend
    colorNA = NA,              # Ensure NA areas are fully transparent
    title = ""
  ) +
  tm_compass(type = "arrow", position = c(.05, .5)) +
  tm_layout(legend.frame = TRUE,
            legend.position = c("left", "bottom"),
            legend.outside.position = .5,
            legend.title.size = 0.8,
            legend.text.size = 0.7,
            legend.title.fontface = "bold",
            inner.margins = c(0, 0, 0, 0))+
  tm_shape(ssnvreg) +
  tm_borders(col = "black", lwd = 1)+
  tm_scalebar(
    position = c("left", "top"), # Place it in the bottom right corner
    text.size = 0.8                  # Adjust text size for readability
  )
  

df <- data.frame(
  Site = c("Alta Toquima", "White Mountain Villages", "Central Sierra Nevada", "Southern Sierra Nevada"),
  Longitude = c(-116.926061, -118.232321, -119.170070, -118.676877),
  Latitude = c(38.741142, 37.530986, 37.504345, 36.719540),
  xmod = c(0, 10, 0, 0)
)

sites <- st_as_sf(df, coords = c("Longitude", "Latitude"), crs = 4326)
sites <- st_transform(sites, crs(west_dem))

df2 <- data.frame(
  City = c("Los Angeles", "Reno", "Las Vegas", "Sacramento", "Fresno"),
  Longitude = c(-118.244685, -119.810089, -115.148716, -121.496186, -119.787142),
  Latitude = c(34.052666, 39.526899, 36.170786, 38.581010, 36.736116),
  xmod = c(0,0,0,0,0)
)

cities <- st_as_sf(df2, coords = c("Longitude", "Latitude"), crs = 4326)
cities <- st_transform(cities, crs(west_dem))


site_map <- tm_shape(sites) +
  tm_symbols(shape = 21, fill = "#619cff", size = .75, fill_alpha = 0.5, 
             col_alpha = 1, col = "#265dab") +
  tm_text("Site", size = 1, xmod = "xmod", ymod = -0.5, fontface = "bold", col = "#265dab",
          options=opt_tm_text(just = "right")) +
  tm_layout(frame = TRUE)

city_map <- tm_shape(cities) +
  tm_symbols(
    shape = 16,        # Use 16 for a filled circle
    size = 0.25,       # Adjust the size to be small
    col = "black"      # Set the color to black
  ) +
  tm_text("City", size = .8, fontface = "bold", xmod = "xmod", ymod = -0.5, options=opt_tm_text(just = "center"))



full_map <- rast +
  site_map +
  city_map

world1 <- world %>%
  filter(continent == "North America") %>%
  filter(!name_long == "United States") %>%
  dplyr::select(name_long, geom) %>%
  rename(NAME = name_long,
         geometry = geom)

us_states1 <- us_states %>%
  dplyr::select(NAME, geometry)

alaska1 <- alaska %>%
  dplyr::select(NAME, geometry)

us_states1 <- st_transform(us_states1, crs(world1))
alaska1 <- st_transform(alaska1, crs(world1))

north_am <- world1 %>%
  rbind(us_states1, alaska1)

north_am_map <- tm_shape(north_am, crs = 9311) + tm_polygons(lwd = .75) +
  tm_shape(region) + tm_borders(lwd = 2, col = "#265dab") +
  tm_layout(frame = TRUE)

vp <- viewport(0.8, 0.154, width = 0.34, height = 0.3)










full_map

ssnvmap <- tm_shape(north_am, crs = 9311) + tm_polygons(lwd = .75) +
  tm_shape(region) + tm_borders(lwd = 1.5, col = "#265dab") +
  tm_layout(frame = TRUE)

print(ssnvmap, vp = vp)






tm_polygons(
  fill = "HPI",
  fill.scale = tm_scale_intervals(
    n = 5, # for n classes 
    style = "fixed",    
    breaks = c(0,1000,2000,3000,4000), # you need n+1 number of breaks
    values = "Greys"))

