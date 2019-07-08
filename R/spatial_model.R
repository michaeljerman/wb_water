library(tidyverse)
library(readstata13)
library(pbapply)
library(geosphere)
library(sf)

dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))

df.stn_pairs <- read.csv("grass/india_stn_pairs.csv")
india_stn_points <- read.csv("grass/india_stn_points.csv", header=F, sep=" ")
stn_vec <- india_stn_points$V4
df.stn_stp <- read.csv("grass/india_stn_plants.csv")

df.stp <- st_read("grass/plants.shp")

df.cpcb.coord <- df.cpcb %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

df.cwc.coord <- df.cwc %>%
    dplyr::select(stncode, latitude_final, longitude_final) %>%
    filter(!is.na(latitude_final), !is.na(latitude_final), !is.na(stncode)) %>%
    distinct()

df.stn.all <- rbind(df.cpcb.coord, df.cwc.coord) %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>%
    group_by(stncode) %>%
    summarize(long = longitude_final[1],
              lat = latitude_final[1])

df.cpcb.fcoli <- df.cpcb %>%
    dplyr::select(stncode, year, fcoli_mean) %>%
    filter(!is.na(fcoli_mean)) %>%
    mutate(fcoli = log(fcoli_mean)) %>%
    filter(fcoli != -Inf) %>%
    group_by(stncode, year) %>%
    summarize(fcoli = mean(fcoli))

df.fcoli <- df.cwc %>%
    dplyr::select(stncode, year, faecalmpn100ml) %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>% 
    filter(!is.na(faecalmpn100ml)) %>%
    mutate(fcoli = log(faecalmpn100ml)) %>%
    filter(fcoli != -Inf) %>%
    group_by(stncode, year) %>%
    summarize(fcoli = mean(fcoli)) %>%
    rbind(df.cpcb.fcoli) 


fcoli_stn <- unique(df.fcoli$stncode)

upstream_year <- function(stncode, year){
    year_stations <- df.fcoli$stncode[df.fcoli$year == year]
    up_stations_all_ind <- df.stn_pairs$up_station[df.stn_pairs$down_station == stncode]
    up_stations_all <- stn_vec[up_stations_all_ind]
    up_stations_all <- up_stations_all[up_stations_all != stncode]
    return(up_stations_all[up_stations_all %in% year_stations])
}


plotfun <- function(stncode, year){
    xlim <- range(df.stn.all$long)
    ylim <- range(df.stn.all$lat)
    plot(df.stn.all$long, df.stn.all$lat, xlim=xlim, ylim=ylim)
    df.stn <- df.stn.all[df.stn.all$stncode == stncode,]
    par(new=T)
    plot(df.stn$long, df.stn$lat, xlim=xlim, ylim=ylim, ann=F, axes=F, col="blue", lwd=5)
    df.up <- df.stn.all[df.stn.all$stncode %in% upstream_year(stncode, year),]
    par(new=T)
    plot(df.up$long, df.up$lat, xlim=xlim, ylim=ylim, ann=F, axes=F, col="red", lwd=5)
}

    
