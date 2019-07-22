library(tidyverse)
library(readstata13)
library(pbapply)
library(lfe)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"
c_dat_dir <- "data/wb_china/"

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

df.poll.i <- rbind(df.cpcb, df.cwc) %>%
    mutate(treat = 0)

df.poll.c <- read.dta13(paste0(c_dat_dir, "water_moniir.dta")) %>%
    rename(stncode=unique_code) %>%
    group_by(stncode, year) %>% 
    summarize(cod = mean(cod),
              nh3 = mean(nh3_n))
    

india_stp_dist <- read.csv("data/india_stn_stp_pairs_distances.csv")
china_stp_dist <- read.csv("data/china_stn_stp_pairs_distances.csv")

stp.i <- read.csv("data/stp_clean.csv") %>%
    rename(stp = index)
stp.c <- read.dta13("data/wb_china/WWTPs_Cities.dta") %>%
    rename(stp = city_fid)

treat_fun_i <- function(stn, year, dist){
    up_stp <- india_stp_dist$stp[india_stp_dist$stncode==stn &
                                 india_stp_dist$dist < dist]
    stp_years <- stp.i$year[stp.i$stp %in% up_stp]
    if (length(stp_years) == 0){
        out <- 0
    } else {
        up_count <- sum(stp_years <= year)
        ## out <- as.numeric(up_count > 0)
        out <- up_count
    }
    return(out)
}

treat_fun_c <- function(stn, year, dist){
    up_stp <- china_stp_dist$stp[china_stp_dist$stncode==stn &
                                 china_stp_dist$dist < dist]
    stp_years <- stp.c$year[stp.c$stp %in% up_stp]
    if (length(stp_years) == 0){
        out <- 0
    } else {
        up_count <- sum(stp_years <= year)
        ## out <- as.numeric(up_count > 0)
        out <- up_count
    }
    return(out)
}

df.poll.i$treat5k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 5)},
    cl = 2)

df.poll.c$treat20k <- pbsapply(1:dim(df.poll.c)[1], function(i){
    treat_fun_c(df.poll.c$stncode[i], df.poll.c$year[i], 20)},
    cl = 2)

df.cod.i <- df.poll.i %>%
    filter(!is.na(cod), cod>0)

df.cod.c <- df.poll.c %>%
    filter(!is.na(cod), cod>0)

"log(cod) ~ treat5k | stncode + year | 0 | stncode " %>% 
    as.formula() %>%
    felm(data=df.cod.i) %>%
    summary()

"log(cod) ~ treat20k | stncode + year | 0 | stncode " %>% 
    as.formula() %>%
    felm(data=df.cod.c) %>%
    summary()

    
    
