library(tidyverse)
library(readstata13)

## Create latlong files for monitors and STPs for use in Grass

monitors <- read.dta13("data/wb_china/water_moniir.dta")

latlong.stn <- monitors %>%
    group_by(unique_code) %>%
    summarize(long = lon[1],
              lat = lat[1]) %>%
    rename(stncode = unique_code)

plants <- read.dta13("data/wb_china/datastep1.dta")
