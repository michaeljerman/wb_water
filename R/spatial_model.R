library(tidyverse)
library(readstata13)
library(pbapply)
library(geosphere)
library(sf)

dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"

df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))





## fcoli clean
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

