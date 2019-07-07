library(tidyverse)
library(readstata13)
library(raster)
library(sp)
library(rgdal)

monitors <- read.dta13("data/wb_china/water_moniir.dta")

latlong.stn <- monitors %>%
    group_by(unique_code) %>%
    summarize(long = lon[1],
              lat = lat[1]) %>%
    rename(stncode = unique_code) %>%
    filter(!is.na(long), !is.na(lat))

plants <- read.dta13("data/wb_china/WWTPs_Cities.dta")

latlong.stp <- plants %>%
    group_by(city_fid) %>%
    summarize(long=x[1],
              lat=y[1]) %>%
    rename(stp = city_fid)

dem <- raster("grass/as_dem_15s/as_dem_15s/w001001.adf")

crs <- crs(dem)

sp.stn <- SpatialPointsDataFrame(latlong.stn[,c("long", "lat")],
    latlong.stn, proj4string = crs)

sp.stp <- SpatialPointsDataFrame(latlong.stp[,c("long", "lat")],
    latlong.stp, proj4string = crs)

writeOGR(sp.stn, dsn=".", layer="china_stations", driver="ESRI Shapefile", overwrite=T)
writeOGR(sp.stp, dsn=".", layer="china_plants", driver="ESRI Shapefile", overwrite=T)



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
