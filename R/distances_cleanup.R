library(tidyverse)
library(readstata13)
library(pbapply)
library(geosphere)
library(sf)

############# India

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

df.stn.all <- rbind(df.cpcb.coord, df.cwc.coord) %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>%
    group_by(stncode) %>%
    summarize(long = longitude_final[1],
              lat = latitude_final[1])

dist_fun <- function(s1, s2){
    longlat1 <- c(df.stn.all$long[df.stn.all$stncode==s1],
                  df.stn.all$lat[df.stn.all$stncode==s1])
    longlat2 <- c(df.stn.all$long[df.stn.all$stncode==s2],
                  df.stn.all$lat[df.stn.all$stncode==s2])
    d <- distHaversine(longlat1, longlat2)/1000
    return(d)
}

india_stn_points <- read.csv("data/india_stn_points.csv", header=F, sep=" ")
stn_vec <- india_stn_points$V4
df.stn_pairs <- read.csv("data/india_stn_pairs.csv") %>%
    mutate(up_station = stn_vec[up_station]) %>%
    filter(up_station != down_station)

df.stn_pairs$dist <- pbsapply(1:dim(df.stn_pairs)[1], function(x){
    dist_fun(df.stn_pairs$up_station[x], df.stn_pairs$down_station[x])
}, cl=2)

write.csv(df.stn_pairs, "data/india_stn_pairs_distances.csv", row.names=F)


## STPs

india_stp_points <- read.csv("data/india_plant_points.csv", header=F, sep=" ")
stp_vec <- india_stp_points$V4

stn_stp_pairs <- read.csv("data/india_stn_plants.csv") %>%
    mutate(stp = stp_vec[stp_index]) %>% 
    select(stncode, stp) %>%
    filter(!is.na(stp))

stp <- st_read("data/plants.shp")

dist_fun_stp <- function(stn, plant){
    longlat1 <- c(df.stn.all$long[df.stn.all$stncode==stn],
                  df.stn.all$lat[df.stn.all$stncode==stn])
    longlat2 <- c(stp$long[stp$stp_index==plant][1],
                  stp$lat[stp$stp_index==plant][1])
    d <- distHaversine(longlat1, longlat2)/1000
    if (is.numeric(d) == T){
        out = d[1]
    } else out <- NA
    return(out)
}

stn_stp_pairs$dist <- pbsapply(1:dim(stn_stp_pairs)[1], function(x){
    dist_fun_stp(stn_stp_pairs$stncode[x], stn_stp_pairs$stp[x])
}, cl=2)

write.csv(stn_stp_pairs, "data/india_stn_stp_pairs_distances.csv", row.names=F)

############# China

dat_dir_c <- "data/wb_china/"

df.stn.all.c <- read.dta13(paste0(dat_dir_c, "water_moniir.dta")) %>%
    select(unique_code, lon, lat) %>%
    rename(stncode=unique_code, long=lon) %>%
    group_by(stncode) %>%
    summarize(long = long[1],
              lat = lat[1])

dist_fun_c <- function(s1, s2){
    longlat1 <- c(df.stn.all.c$long[df.stn.all.c$stncode==s1],
                  df.stn.all.c$lat[df.stn.all.c$stncode==s1])
    longlat2 <- c(df.stn.all.c$long[df.stn.all.c$stncode==s2],
                  df.stn.all.c$lat[df.stn.all.c$stncode==s2])
    d <- distHaversine(longlat1, longlat2)/1000
    return(d)
}

china_stn_points <- read.csv("data/china_stn_points.csv", header=F, sep=" ")
stn_vec_c <- china_stn_points$V4
df.stn_pairs.c <- read.csv("data/china_stn_pairs.csv") %>%
    mutate(up_station = stn_vec_c[up_station]) %>%
    filter(up_station != down_station)

df.stn_pairs.c$dist <- pbsapply(1:dim(df.stn_pairs.c)[1], function(x){
    dist_fun_c(df.stn_pairs.c$up_station[x], df.stn_pairs.c$down_station[x])
}, cl=2)

write.csv(df.stn_pairs.c, "data/china_stn_pairs_distances.csv", row.names=F)


## STPs

china_stp_points <- read.csv("data/china_plant_points.csv", header=F, sep=" ")
stp_vec_c <- china_stp_points$V4

stn_stp_pairs_c <- read.csv("data/china_stn_plants.csv") %>%
    mutate(stp = stp_vec_c[stp_index]) %>% 
    select(stncode, stp) %>%
    filter(!is.na(stp))

stp.c <- st_read("data/china_plants.shp")

dist_fun_stp_c <- function(stn, plant){
    longlat1 <- c(df.stn.all.c$long[df.stn.all.c$stncode==stn],
                  df.stn.all.c$lat[df.stn.all.c$stncode==stn])
    longlat2 <- c(stp.c$long[stp.c$stp==plant][1],
                  stp.c$lat[stp.c$stp==plant][1])
    d <- distHaversine(longlat1, longlat2)/1000
    if (is.numeric(d) == T){
        out = d[1]
    } else out <- NA
    return(out)
}

stn_stp_pairs_c$dist <- pbsapply(1:dim(stn_stp_pairs_c)[1], function(x){
    dist_fun_stp_c(stn_stp_pairs_c$stncode[x], stn_stp_pairs_c$stp[x])
}, cl=2)

write.csv(stn_stp_pairs_c, "data/china_stn_stp_pairs_distances.csv", row.names=F)

