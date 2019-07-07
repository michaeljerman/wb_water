library(tidyverse)
library(readstata13)
library(raster)
library(sp)
library(rgdal)

dat_dir <- "WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))

dem <- raster("data/india_dem.tif")

df.stp <- read.csv("data/stp_clean.csv") %>%
    dplyr::select(index, long, lat) %>%
    filter(!is.na(long), !is.na(lat)) %>%
    rename(stp_index = index)

df.cpcb.stn <- df.cpcb %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

df.cwc.stn <- df.cwc %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

df.stn <- rbind(df.cpcb.stn, df.cwc.stn) %>%
    mutate(stncode = gsub(" ", "_", stncode))

write.csv(df.stn, "data/stations_latlong.csv", row.names=F)

crs <- crs(dem)

sp.stn <- SpatialPointsDataFrame(df.stn[,c("longitude_final", "latitude_final")],
    df.stn, proj4string = crs)

sp.stp <- SpatialPointsDataFrame(df.stp[,c("long", "lat")],
    df.stp, proj4string = crs)

writeOGR(sp.stn, dsn="data", layer="stations", driver="ESRI Shapefile", overwrite=T)
writeOGR(sp.stp, dsn="data", layer="plants", driver="ESRI Shapefile", overwrite=T)
