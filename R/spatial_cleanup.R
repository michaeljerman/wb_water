library(tidyverse)
library(readstata13)
library(pbapply)
library(geosphere)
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

## df.stp <- stp %>% data.frame()

## stncode <- stn_stp_pairs$stncode[1200]
## stp_stncode <- stn_stp_pairs$stp[stn_stp_pairs$stncode==stncode]
## plot(df.stp[, c("long", "lat")])
## par(new=T)
## plot(stp$long[stp$stp_index %in% stp_stncode], stp$lat[stp$stp_index %in% stp_stncode], xlim=range(df.stn.all$long), ylim=range(df.stn.all$lat), col="red", lwd=5)
## par(new=T)
## plot(df.stn.all[df.stn.all$stncode == stncode, c("long", "lat")], xlim=range(df.stn.all$long), ylim=range(df.stn.all$lat), col="blue", lwd=5)
        
