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
})




############ SAVE THIS!!!!
## ## fcoli clean
## df.cpcb.fcoli <- df.cpcb %>%
##     dplyr::select(stncode, year, fcoli_mean) %>%
##     filter(!is.na(fcoli_mean)) %>%
##     mutate(fcoli = log(fcoli_mean)) %>%
##     filter(fcoli != -Inf) %>%
##     group_by(stncode, year) %>%
##     summarize(fcoli = mean(fcoli))

## df.fcoli <- df.cwc %>%
##     dplyr::select(stncode, year, faecalmpn100ml) %>%
##     mutate(stncode = gsub(" ", "_", stncode)) %>% 
##     filter(!is.na(faecalmpn100ml)) %>%
##     mutate(fcoli = log(faecalmpn100ml)) %>%
##     filter(fcoli != -Inf) %>%
##     group_by(stncode, year) %>%
##     summarize(fcoli = mean(fcoli)) %>%
##     rbind(df.cpcb.fcoli) 


## fcoli_stn <- unique(df.fcoli$stncode)

