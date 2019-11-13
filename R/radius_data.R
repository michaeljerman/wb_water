library(tidyverse)
library(readstata13)
library(geosphere) # for haversine distance
library(pbapply)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"
c_dat_dir <- "data/wb_china/"

## df.coord.i <-read.dta13("data/wb_india/wqdata_surfacewater.dta") %>%
df.coord.i <-read.dta13("data/wb_india/wqdata_surfacewater_v2.dta") %>%    
    mutate(stncode = gsub(" ", "_", stncode)) %>% 
    group_by(stncode) %>%
    summarize(lat = latitude_final[1],
              long = longitude_final[1])
    
df.coord.c <- read.dta13(paste0(c_dat_dir, "water_moniir.dta")) %>%
    rename(stncode=unique_code) %>%
    group_by(stncode) %>%
    summarize(lat = lat[1],
              long = lon[1])
    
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
    p_lat <- stp.i$lat[stp.i$stp == p][1]
    p_long <- stp.i$long[stp.i$stp == p][1]
    p_year <- stp.i$year[stp.i$stp == p][1]
    
    down_stations <- india_stp_dist$stncode[india_stp_dist$stp == p]
    df.p.down <- df.coord.i %>%
        filter(stncode %in% down_stations) %>%
        mutate(stp = p,
               downstream = 1,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long,
               dist=0)
             
    up_stations_all <- india_stn_dist$up_station[india_stn_dist$down_station %in% down_stations]
    up_stations <- up_stations_all[!(up_stations_all %in% down_stations)]
    df.p.up <- df.coord.i %>%
        filter(stncode %in% up_stations) %>%
        mutate(stp = p,
               downstream = 0,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long,
               dist=0)

    df.p <- rbind(df.p.up, df.p.down)

    if (dim(df.p)[1] > 0){
        for (i in 1:dim(df.p)[1]){
            df.p$dist[i] <-  distHaversine(c(df.p$long[i], df.p$lat[i]),
                                           c(df.p$stp_long[i],
                                             df.p$stp_lat[i]))/1000
        }
        
        df.p.10 <- df.p %>% filter(dist <= 10)
        df.p.25 <- df.p %>% filter(dist <= 25)
        df.p.50 <- df.p %>% filter(dist <= 50)

        if (dim(df.p.10)[1] > 0){
            stp.10.i[[paste0(p)]] <- df.p.10
        }
        if (dim(df.p.25)[1] > 0){
            stp.25.i[[paste0(p)]] <- df.p.25
        }
        if (dim(df.p.50)[1] > 0){
            stp.50.i[[paste0(p)]] <- df.p.50
        }
    }
}

df.i.10 <- do.call(rbind, stp.10.i)
dups.i.10 <- duplicated(paste0(df.i.10$stncode, df.i.10$stp_year))
df.i.10 <- df.i.10[!(dups.i.10),]

df.i.25 <- do.call(rbind, stp.25.i)
dups.i.25 <- duplicated(paste0(df.i.25$stncode, df.i.25$stp_year))
df.i.25 <- df.i.25[!(dups.i.25),]

df.i.50 <- do.call(rbind, stp.50.i)
dups.i.50 <- duplicated(paste0(df.i.50$stncode, df.i.50$stp_year))
df.i.50 <- df.i.50[!(dups.i.50),]


df.poll.i <-read.dta13("data/wb_india/wqdata_surfacewater.dta") %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>% 
    group_by(stncode, year) %>%
    summarize(bod = mean(bod_mean),
              cod = mean(cod_mean),
              fcoli = mean(fcoli_mean),
              do = mean(do_mean),
              totcoli = mean(totcoli_mean),
              nitrate = mean(nitrateNnitriteN_mean),
              tss = mean(tss_mean)) %>%
    mutate(t = year - min(year) + 1)

radfun10 <- function(i){
    stn <- df.i.10$stncode[i]
    yr <- df.i.10$stp_year[i]
    down <- df.i.10$downstream[i]
    p <- df.i.10$stp[i]
    min_year <- yr - 5
    max_year <- yr + 5
    df.out <- df.poll.i %>%
        filter(stncode==stn,
               year >= min_year,
               year <= max_year) %>%
        mutate(stp=p,
               tau=year - yr,
               downstream = down)
    return(df.out)
}

l.i.10k <- pblapply(1:dim(df.i.10)[1], radfun10, cl=3)
df.i.poll.10 <- do.call(rbind, l.i.10k)         

radfun25 <- function(i){
    stn <- df.i.25$stncode[i]
    yr <- df.i.25$stp_year[i]
    down <- df.i.25$downstream[i]
    p <- df.i.25$stp[i]
    min_year <- yr - 5
    max_year <- yr + 5
    df.out <- df.poll.i %>%
        filter(stncode==stn,
               year >= min_year,
               year <= max_year) %>%
        mutate(stp=p,
               tau=year - yr,
               downstream = down)
    return(df.out)
}

l.i.25k <- pblapply(1:dim(df.i.25)[1], radfun25, cl=3)
df.i.poll.25 <- do.call(rbind, l.i.25k)         

radfun50 <- function(i){
    stn <- df.i.50$stncode[i]
    yr <- df.i.50$stp_year[i]
    down <- df.i.50$downstream[i]
    p <- df.i.50$stp[i]
    min_year <- yr - 5
    max_year <- yr + 5
    df.out <- df.poll.i %>%
        filter(stncode==stn,
               year >= min_year,
               year <= max_year) %>%
        mutate(stp=p,
               tau=year - yr,
               downstream = down)
    return(df.out)
}

l.i.50k <- pblapply(1:dim(df.i.50)[1], radfun50, cl=3)
df.i.poll.50 <- do.call(rbind, l.i.50k)

write.csv(df.i.poll.10, "data/india_radius_10k", row.names=F)
write.csv(df.i.poll.25, "data/india_radius_25k", row.names=F)
write.csv(df.i.poll.50, "data/india_radius_50k", row.names=F)

        
### China
stp.10.c <- list()
stp.25.c <- list()
stp.50.c <- list()

for (p in unique(stp.c$stp)){
    p_lat <- stp.c$y[stp.c$stp == p][1]
    p_long <- stp.c$x[stp.c$stp == p][1]
    p_year <- stp.c$year[stp.c$stp == p][1]
    
    down_stations <- china_stp_dist$stncode[china_stp_dist$stp == p]
    df.p.down <- df.coord.c %>%
        filter(stncode %in% down_stations) %>%
        mutate(stp = p,
               downstream = 1,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long,
               dist=0)
             
    up_stations_all <- china_stn_dist$up_station[china_stn_dist$down_station %in% down_stations]
    up_stations <- up_stations_all[!(up_stations_all %in% down_stations)]
    df.p.up <- df.coord.c %>%
        filter(stncode %in% up_stations) %>%
        mutate(stp = p,
               downstream = 0,
               stp_year = p_year,
               stp_lat = p_lat,
               stp_long = p_long,
               dist=0)

    df.p <- rbind(df.p.up, df.p.down)

    if (dim(df.p)[1] > 0){
        for (i in 1:dim(df.p)[1]){
            df.p$dist[i] <-  distHaversine(c(df.p$long[i], df.p$lat[i]),
                                           c(df.p$stp_long[i],
                                             df.p$stp_lat[i]))/1000
        }
        
        df.p.10 <- df.p %>% filter(dist <= 10)
        df.p.25 <- df.p %>% filter(dist <= 25)
        df.p.50 <- df.p %>% filter(dist <= 50)

        if (dim(df.p.10)[1] > 0){
            stp.10.c[[paste0(p)]] <- df.p.10
        }
        if (dim(df.p.25)[1] > 0){
            stp.25.c[[paste0(p)]] <- df.p.25
        }
        if (dim(df.p.50)[1] > 0){
            stp.50.c[[paste0(p)]] <- df.p.50
        }
    }
}

df.i.10 <- do.call(rbind, stp.10.i)
dups.i.10 <- duplicated(paste0(df.i.10$stncode, df.i.10$stp_year))
df.i.10 <- df.i.10[!(dups.i.10),]

df.c.25 <- do.call(rbind, stp.25.c)
dups.c.25 <- duplicated(paste0(df.c.25$stncode, df.c.25$stp_year))
df.c.25 <- df.c.25[!(dups.c.25),]

df.c.50 <- do.call(rbind, stp.50.c)
dups.c.50 <- duplicated(paste0(df.c.50$stncode, df.c.50$stp_year))
df.c.50 <- df.c.50[!(dups.c.50),]

df.poll.c <- read.dta13(paste0(c_dat_dir, "water_moniir.dta")) %>%
    rename(stncode=unique_code) %>%
    group_by(stncode, year) %>% 
    summarize(cod = mean(cod),
              nh3 = mean(nh3_n)) %>%
    mutate(t = year - min(year) + 1)

radfun25.c <- function(i){
    stn <- df.c.25$stncode[i]
    yr <- df.c.25$stp_year[i]
    down <- df.c.25$downstream[i]
    p <- df.c.25$stp[i]
    min_year <- yr - 5
    max_year <- yr + 5
    df.out <- df.poll.c %>%
        filter(stncode==stn,
               year >= min_year,
               year <= max_year) %>%
        mutate(stp=p,
               tau=year - yr,
               downstream = down)
    return(df.out)
}

l.c.25k <- pblapply(1:dim(df.c.25)[1], radfun25.c, cl=3)
df.c.poll.25 <- do.call(rbind, l.c.25k)         

radfun50.c <- function(i){
    stn <- df.c.50$stncode[i]
    yr <- df.c.50$stp_year[i]
    down <- df.c.50$downstream[i]
    p <- df.c.50$stp[i]
    min_year <- yr - 5
    max_year <- yr + 5
    df.out <- df.poll.c %>%
        filter(stncode==stn,
               year >= min_year,
               year <= max_year) %>%
        mutate(stp=p,
               tau=year - yr,
               downstream = down)
    return(df.out)
}

l.c.50k <- pblapply(1:dim(df.c.50)[1], radfun50.c, cl=3)
df.c.poll.50 <- do.call(rbind, l.c.50k)

write.csv(df.c.poll.25, "data/china_radius_25k", row.names=F)
write.csv(df.c.poll.50, "data/china_radius_50k", row.names=F)
