library(tidyverse)
library(readstata13)
library(geosphere) # for haversine distance
library(pbapply)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"
c_dat_dir <- "data/wb_china/"

df.coord.i <-read.dta13("data/wb_india/wqdata_surfacewater.dta") %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>% 
    group_by(stncode) %>%
    summarize(lat = lat[1],
              long = long[1])
    
df.coord.c <- read.dta13(paste0(c_dat_dir, "water_moniir.dta")) %>%
    rename(stncode=unique_code) %>%
    group_by(stncode) %>%
    summarize(lat = lat[1],
              long = long[1])
    
india_stp_dist <- read.csv("data/india_stn_stp_pairs_distances.csv")
china_stp_dist <- read.csv("data/china_stn_stp_pairs_distances.csv")

india_stn_dist <- read.csv("data/india_stn_pairs_distances.csv")
china_stn_dist <- read.csv("data/china_stn_pairs_distances.csv")

stp.i <- read.csv("data/stp_clean.csv") %>%
    rename(stp = index)
stp.c <- read.dta13("data/wb_china/WWTPs_Cities.dta") %>%
    rename(stp = city_fid)

stp.10.i <- list()
stp.25.i <- list()
stp.50.i <- list()

for (p in unique(stp.i$stp)){
    p_lat <- india_stp_dist$lat[india_stp_dist$stp == p][1]
    p_long <- india_stp_dist$long[india_stp_dist$stp == p][1]
    p_year <- india_stp_dist$year[india_stp_dist$stp == p][1]
    
    down_stations <- india_stp_dist$stncode[india_stp_dist$stp == p]
    df.p.down <- df.coord.i %>%
        filter(stncode %in% down_stations) %>%
        mutate(stp = p,
               downstream = 1,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long)
             
    up_stations_all <- india_stn_dist$up_station[india_stn_dist$down_station %in% down_stations]
    up_stations <- up_stations_all[!(up_stations_all %in% down_stations)]
    df.p.up <- df.coord.i %>%
        filter(stncode %in% up_stations) %>%
        mutate(stp = p,
               downstream = 0,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long)
    df.p <- rbind(df.p.up, df.p.down) %>%
        mutate(dist = distHaversine(c(lat, long), c(stp_lat, stp_long))/1000) %>%
        filter(dist <= 50)

    stp.10.i[[p]] <- df.p %>% filter(dist <= 10)
    stp.25.i[[p]] <- df.p %>% filter(dist <= 25)
    stp.50.i[[p]] <- df.p %>% filter(dist <= 50)
    print(p)
}


                   

    

        
