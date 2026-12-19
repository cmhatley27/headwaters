library(tidyverse)
source('scripts/functions/load_gages.R')
#all headwaters
hw <- filter(all_gage_info, 
             order <= 3)
#all downstreams
ds <- filter(all_gage_info, 
             order > 3)

#new england
ne <- filter(all_gage_info,
             order <= 3,
             huc2 == '01')

#mid-atlantic
ma <- filter(all_gage_info,
             order <= 3,
             huc2 == '02')

#mid-atlantic
cp <- filter(all_gage_info,
             order <= 3,
             huc2 %in% c('05', '07'))

#mid-atlantic
mtn <- filter(all_gage_info,
             order <= 3,
             huc2 %in% c('14', '17'))


site_sets <- list(
  'hw' = hw$site_no,
  'ds' = ds$site_no,
  'mtn' = mtn$site_no,
  'cp' = cp$site_no,
  'ne' = ne$site_no,
  'ma' = ma$site_no
)

