library(tidyverse)
library(readstata13)
library(geosphere) # for haversine distance
library(pbapply)

dat_dir <- "WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))

df.stp <- read.csv("data/stp_clean.csv") %>%
    filter(!is.na(long), !is.na(lat), !is.na(year)) %>% 
    rename(stp_index = index)

df.stn_pairs <- read.csv("data/stn_pairs.csv")
df.stn_stp <- read.csv("data/stn_plants.csv")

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

stn.mat <- as.matrix(df.stn.all[,2:3])

stp_vec <- unique(df.stp$stp_index)

### Set radius
d <- 100000

upstream_stp <- function(station, plant){
    up_stps <- df.stn_stp$stp_index[df.stn_stp$stncode == station]
    return(plant %in% up_stps)
}

stp_radius <- function(stp){
    year  <- df.stp$year[df.stp$stp_index == stp]
    stp_longlat <- df.stp[df.stp$stp_index==stp, c("long", "lat")]
    stp_coord <- c(stp_longlat$long, stp_longlat$lat)

    distances <- distHaversine(stp_coord, stn.mat)

    stn.radius <- df.stn.all$stncode[which(distances < d)]

    dist_vec <- distances[which(distances < d)]

    if (length(dist_vec) > 0){

        stp_df <- data.frame(downstream = sapply(stn.radius,
                                                 function(x) upstream_stp(x, stp)),
                             stncode = stn.radius,
                             stp_index = stp,
                             stp_distance = dist_vec,
                             stp_year = year)
    } else {
        stp_df <- data.frame(downstream = NA,
                             stncode = NA,
                             stp_index = stp,
                             stp_distance = NA,
                             stp_year)
    }
    
    return(stp_df)
}

radius.list <- pblapply(stp_vec, stp_radius, cl = 8)

df.radius <- do.call(rbind, radius.list)

write.csv(df.radius, "data/stp_stn_radius.csv", row.names=F)
