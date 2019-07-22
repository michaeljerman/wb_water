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

df.years <- df.poll.i %>%
    group_by(stncode) %>%
    summarize(min_year = min(year),
              max_year = max(year)) %>%
    mutate(up_stns = 0)

stp.i <- read.csv("data/stp_clean.csv") %>%
    rename(stp = index)

stp_dist <- read.csv("data/india_stn_stp_pairs_distances.csv") %>%
    filter(dist < 50) %>%
    left_join(stp.i)

ind <- seq(1:dim(df.poll.i)[1])

dist <- function(stn, yr){
    d <- rep(0, 6)
    df.t <- stp_dist %>%
        filter(stncode==stn)
    if (dim(df.t)[1] > 0){
        df.out <- df.t %>%
            filter(year <= yr)
        d[1] <- dim(df.out)[1]
        d[2] <- sum(df.out$dist)
        d[3] <- sum(df.out$dist^2)
        d[4] <- sum(df.out$dist^3)
        d[5] <- sum(df.out$dist^4)
        d[6] <- sum(df.out$dist^5) 
    } 
    return(d)
}

dist_list <- pblapply(ind, function(i){
    dist(df.poll.i$stncode[i], df.poll.i$year[i])
}, cl=2)

df.poll <- df.poll.i %>%
    mutate(dist0 = 0,
           dist1 = 0,
           dist2 = 0,
           dist3 = 0,
           dist4 = 0,
           dist5 = 0)

for (i in ind){
    d <- dist_list[[i]]
    df.poll$dist0[i] <- d[1]
    df.poll$dist1[i] <- d[2]
    df.poll$dist2[i] <- d[3]
    df.poll$dist3[i] <- d[4]
    df.poll$dist4[i] <- d[5]
    df.poll$dist5[i] <- d[6]
}

df.fcoli <- df.poll %>%
    filter(!is.na(fcoli), fcoli > 0) %>%
    mutate(logfcoli = log(fcoli))
paste0("logfcoli ~ ",
       "dist0 + dist1 + dist2 + dist3",
       "| stncode + year | 0 | stncode") %>%
    as.formula() %>%
    felm(data=df.fcoli) %>%
    summary()

df.bod <- df.poll %>%
    filter(!is.na(bod), bod > 0) %>%
    mutate(logbod = log(bod))
paste0("logbod ~ ",
       "dist0 + dist1 + dist2 + dist3",
       "| stncode + year | 0 | stncode") %>%
    as.formula() %>%
    felm(data=df.bod) %>%
    summary()

df.cod <- df.poll %>%
    filter(!is.na(cod), cod > 0) %>%
    mutate(logcod = log(cod))
paste0("logcod ~ ",
       "dist0 + dist1 + dist2 + dist3",
       "| stncode + year | 0 | stncode") %>%
    as.formula() %>%
    felm(data=df.cod) %>%
    summary()

    
