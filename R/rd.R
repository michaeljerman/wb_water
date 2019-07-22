library(tidyverse)
library(readstata13)
library(pbapply)
library(lfe)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(ind_dat_dir, "cpcb_data_all.dta")) %>%
    group_by(stncode, year) %>% 
    summarize(bod = mean(bod_mean),
              cod = mean(cod_mean),
              fcoli = mean(fcoli_mean),
              n02 = mean(nitrite_mean),
              n03 = mean(nitrate_mean)) %>%
    mutate(no2no3 = NA, ec1 = NA, ec2 = NA)

df.cwc <- read.dta13(paste0(ind_dat_dir, "cwc_data_all.dta")) %>%
    mutate(stncode = gsub(" ", "_", stncode)) %>%
    group_by(stncode, year) %>% 
    summarize(bod = mean(bodmgl),
             cod = mean(codmgl),
             fcoli = mean(faecalmpn100ml),
             no2no3 = mean(no2no3mgnl),
             ec1 = mean(ec_genumhocm),
             ec2 = mean(ec_fldumhocm)) %>%
    mutate(no2 = NA, n03 = NA)

df.poll.i <- rbind(df.cpcb, df.cwc)

stp.i <- read.csv("data/stp_clean.csv") %>%
    rename(stp = index)

stp_dist <- read.csv("data/india_stn_stp_pairs_distances.csv") %>%
    left_join(stp.i)
 
stps <- unique(stp_dist$stp)

df.bod <- df.poll.i %>%
    filter(!is.na(bod) & bod > 0)

down1yrbod <- function(plant){
    postyears <- 5
    df.t <- stp_dist %>%
        filter(stp == plant)
    yr <- df.t$year[1]
    pre_stns <- unique(df.bod$stncode[df.bod$year == yr - 1])
    post_stns <- unique(df.bod$stncode[df.bod$year == yr + postyears])
    year_stns <- pre_stns[pre_stns %in% post_stns]
    down_stns <- df.t$stncode[df.t$stncode %in% year_stns]                      
    if(length(down_stns)>0){
        df.out <- df.bod %>%
            filter(stncode %in% down_stns) %>%
            group_by(stncode) %>%
            summarize(diff = log(bod[year==yr+postyears]/bod[year==yr-1])) %>%
            mutate(stp = plant, dist = 0, downstream=1)
        df.out$dist <- sapply(df.out$stncode, function(x){
            df.t$dist[df.t$stncode == x][1]})
    } else {df.out = NA}
    return(df.out)
}

bodlist1yr <- pblapply(stps, down1yrbod, cl=2)
bod1yr <- do.call(rbind, bodlist1yr)
    
        
    
