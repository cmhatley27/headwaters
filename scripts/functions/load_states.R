# Read spatial data for mapping -------------------------------------------
require(sf)

dir_states <- file.path('data','shapefiles','states','States_shapefile.shp')
states <- st_read(dir_states) %>%
  filter(State_Code != 'AK', State_Code != 'HI') %>%
  st_transform(., 5070)
huc2s <- st_read('data/shapefiles/huc2s/huc2.shp')
rm(dir_states)