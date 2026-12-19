library(nhdplusTools)
library(sf)
library(tidyverse)
source('scripts/functions/load_states.R')

conus <- st_union(states)

huc_ids <- str_pad(as.character(1:18), width = 2, pad = '0', side = 'left')

hucs <- get_huc(id = huc_ids, type = 'huc02', t_srs = 5070)

hucs_clip <- st_intersection(hucs, conus)
st_int
ggplot() +
  geom_sf(data = hucs) +
  geom_sf(data = conus, color = 'red', fill = NA)

st_write(hucs_clip, 'data/shapefiles/huc2s/huc2.shp')


hucs <- st_read('data/shapefiles/huc2s/huc2.shp')
