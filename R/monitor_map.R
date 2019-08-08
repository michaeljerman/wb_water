library(tidyverse)
library(OpenStreetMap)
library(readstata13)
library(sf)

dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))

df.cpcb.coord <- df.cpcb %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

df.cwc.coord <- df.cwc %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

stn <- rbind(df.cpcb.coord, df.cwc.coord) %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>%
    group_by(stncode) %>%
    summarize(long = longitude_final[1],
              lat = latitude_final[1])

stp <- st_read("data/plants.shp")
stp.c <- st_read("data/china_plants.shp")

location = c(min(stp$long)-4, min(stp$lat)-3, max(stp$long)+5.5, max(stp$lat)+2)

# Fetch the map
ind = get_map(location = location, source = "osm")

p <- ggmap(ind) +
    geom_point(data=stn, aes(x=long, y=lat), color="red") +
    theme_bw() + xlab("") + ylab("")
ggsave(filename="figures/stnmap.png", plot=p, width=7, height=7)

## China

dat_dir_c <- "data/wb_china/"

stn.c <- read.dta13(paste0(dat_dir_c, "water_moniir.dta")) %>%
    select(unique_code, lon, lat) %>%
    rename(stncode=unique_code, long=lon) %>%
    group_by(stncode) %>%
    summarize(long = long[1],
              lat = lat[1])


location.c = c(min(stp.c$long)-4, min(stp.c$lat)-3, max(stp.c$long)+5.5, max(stp.c$lat)+2)


# Fetch the map
chn = get_map(location = location.c, source = "osm")

p.c <- ggmap(chn) +
    geom_point(data=stn.c, aes(x=long, y=lat), color="red") +
    theme_bw() + xlab("") + ylab("")
p.c

ggsave(filename="figures/stnmap_c.png", plot=p.c, width=7, height=7)
