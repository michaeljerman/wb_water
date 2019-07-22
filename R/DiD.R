library(tidyverse)
library(readstata13)
library(pbapply)
library(lfe)
library(stargazer)
library(starpolishr)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"
c_dat_dir <- "data/wb_china/"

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
    
df.poll.c <- read.dta13(paste0(c_dat_dir, "water_moniir.dta")) %>%
    rename(stncode=unique_code) %>%
    group_by(stncode, year) %>% 
    summarize(cod = mean(cod),
              nh3 = mean(nh3_n)) %>%
    mutate(t = year - min(year) + 1)
    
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

################################ China regs
#################### 25km

df.poll.c$treat25k <- pbsapply(1:dim(df.poll.c)[1], function(i){
    treat_fun_c(df.poll.c$stncode[i], df.poll.c$year[i], 25)},
    cl = 3)

## China nh3
df.nh3.c <- df.poll.c %>%
    filter(!is.na(nh3), nh3>0)

lm.c.25 <- list()

df.nh3.c$treat <- df.nh3.c$treat25k
lm.c.25[["nh3.fe"]] <- paste0("log(nh3) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

df.nh3.c$treat <- df.nh3.c$treat25k
lm.c.25[["nh3.t"]] <- paste0("log(nh3) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

df.nh3.c$treat <- df.nh3.c$treat25k
lm.c.25[["nh3.fe.t"]] <- paste0("log(nh3) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

## China cod
df.cod.c <- df.poll.c %>%
    filter(!is.na(cod), cod>0)

df.cod.c$treat <- df.cod.c$treat25k
lm.c.25[["cod.fe"]] <- paste0("log(cod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c) 

df.cod.c$treat <- df.cod.c$treat25k
lm.c.25[["cod.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c) 

df.cod.c$treat <- df.cod.c$treat25k
lm.c.25[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c)

#################### 50km

df.poll.c$treat50k <- pbsapply(1:dim(df.poll.c)[1], function(i){
    treat_fun_c(df.poll.c$stncode[i], df.poll.c$year[i], 50)},
    cl = 3)

## China nh3
df.nh3.c <- df.poll.c %>%
    filter(!is.na(nh3), nh3>0)

lm.c.50 <- list()

df.nh3.c$treat <- df.nh3.c$treat50k
lm.c.50[["nh3.fe"]] <- paste0("log(nh3) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

df.nh3.c$treat <- df.nh3.c$treat50k
lm.c.50[["nh3.t"]] <- paste0("log(nh3) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

df.nh3.c$treat <- df.nh3.c$treat50k
lm.c.50[["nh3.fe.t"]] <- paste0("log(nh3) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nh3.c) 

## China cod
df.cod.c <- df.poll.c %>%
    filter(!is.na(cod), cod>0)

df.cod.c$treat <- df.cod.c$treat50k
lm.c.50[["cod.fe"]] <- paste0("log(cod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c) 

df.cod.c$treat <- df.cod.c$treat50k
lm.c.50[["cod.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c) 

df.cod.c$treat <- df.cod.c$treat50k
lm.c.50[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.c)


s25.c <- stargazer(lm.c.25,
          keep = "treat",
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "No", "Yes"), 3))))

s50.c <- stargazer(lm.c.50,
          keep = "treat",
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "No", "Yes"), 3))))

star_panel(s25.c, s50.c,
           panel.names=c("$d(i,s) < 35km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>% 
star_notes_tex(note.type="caption", note="here is a note") %>%
star_sidewaystable() %>% 
star_tex_write(file="figures/did_china.tex")




################################ India regs
#################### 10km

df.poll.i$treat10k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 10)},
    cl = 3)

df.poll.i$treat25k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 25)},
    cl = 3)

df.poll.i$treat50k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 50)},
    cl = 3)

## India bod
df.bod.i <- df.poll.i %>%
    filter(!is.na(bod), bod>0)

lm.i.10 <- list()

df.bod.i$treat <- df.bod.i$treat10k
lm.i.10[["bod.fe"]] <- paste0("log(bod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat10k
lm.i.10[["bod.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat10k
lm.i.10[["bod.fe.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

## India cod
df.cod.i <- df.poll.i %>%
    filter(!is.na(cod), cod>0)

df.cod.i$treat <- df.cod.i$treat10k
lm.i.10[["cod.fe"]] <- paste0("log(cod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat10k
lm.i.10[["cod.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat10k
lm.i.10[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

## India fcoli
df.fcoli.i <- df.poll.i %>%
    filter(!is.na(fcoli), fcoli>0)

df.fcoli.i$treat <- df.fcoli.i$treat10k
lm.i.10[["fcoli.fe"]] <- paste0("log(fcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat10k
lm.i.10[["fcoli.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat10k
lm.i.10[["fcoli.fe.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

## India do
df.do.i <- df.poll.i %>%
    filter(!is.na(do), do>0)

df.do.i$treat <- df.do.i$treat10k
lm.i.10[["do.fe"]] <- paste0("log(do) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat10k
lm.i.10[["do.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat10k
lm.i.10[["do.fe.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i)

## India totcoli
df.totcoli.i <- df.poll.i %>%
    filter(!is.na(totcoli), totcoli>0)

df.totcoli.i$treat <- df.totcoli.i$treat10k
lm.i.10[["totcoli.fe"]] <- paste0("log(totcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat10k
lm.i.10[["totcoli.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat10k
lm.i.10[["totcoli.fe.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

## India nitrate
df.nitrate.i <- df.poll.i %>%
    filter(!is.na(nitrate), nitrate>0)

df.nitrate.i$treat <- df.nitrate.i$treat10k
lm.i.10[["nitrate.fe"]] <- paste0("log(nitrate) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat10k
lm.i.10[["nitrate.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat10k
lm.i.10[["nitrate.fe.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 



## India tss
df.tss.i <- df.poll.i %>%
    filter(!is.na(tss), tss>0)

df.tss.i$treat <- df.tss.i$treat10k
lm.i.10[["tss.fe"]] <- paste0("log(tss) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat10k
lm.i.10[["tss.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat10k
lm.i.10[["tss.fe.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 


#################### 25km

## India bod

lm.i.25 <- list()

df.bod.i$treat <- df.bod.i$treat25k
lm.i.25[["bod.fe"]] <- paste0("log(bod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat25k
lm.i.25[["bod.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat25k
lm.i.25[["bod.fe.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

## India cod

df.cod.i$treat <- df.cod.i$treat25k
lm.i.25[["cod.fe"]] <- paste0("log(cod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat25k
lm.i.25[["cod.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat25k
lm.i.25[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

## India fcoli

df.fcoli.i$treat <- df.fcoli.i$treat25k
lm.i.25[["fcoli.fe"]] <- paste0("log(fcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat25k
lm.i.25[["fcoli.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat25k
lm.i.25[["fcoli.fe.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

## India do

df.do.i$treat <- df.do.i$treat25k
lm.i.25[["do.fe"]] <- paste0("log(do) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat25k
lm.i.25[["do.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat25k
lm.i.25[["do.fe.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i)

## India totcoli

df.totcoli.i$treat <- df.totcoli.i$treat25k
lm.i.25[["totcoli.fe"]] <- paste0("log(totcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat25k
lm.i.25[["totcoli.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat25k
lm.i.25[["totcoli.fe.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

## India nitrate

df.nitrate.i$treat <- df.nitrate.i$treat25k
lm.i.25[["nitrate.fe"]] <- paste0("log(nitrate) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat25k
lm.i.25[["nitrate.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat25k
lm.i.25[["nitrate.fe.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 



## India tss

df.tss.i$treat <- df.tss.i$treat25k
lm.i.25[["tss.fe"]] <- paste0("log(tss) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat25k
lm.i.25[["tss.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat25k
lm.i.25[["tss.fe.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 


#################### 50km

## India bod

lm.i.50 <- list()

df.bod.i$treat <- df.bod.i$treat50k
lm.i.50[["bod.fe"]] <- paste0("log(bod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat50k
lm.i.50[["bod.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

df.bod.i$treat <- df.bod.i$treat50k
lm.i.50[["bod.fe.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.bod.i) 

## India cod

df.cod.i$treat <- df.cod.i$treat50k
lm.i.50[["cod.fe"]] <- paste0("log(cod) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat50k
lm.i.50[["cod.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

df.cod.i$treat <- df.cod.i$treat50k
lm.i.50[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.cod.i) 

## India fcoli

df.fcoli.i$treat <- df.fcoli.i$treat50k
lm.i.50[["fcoli.fe"]] <- paste0("log(fcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat50k
lm.i.50[["fcoli.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

df.fcoli.i$treat <- df.fcoli.i$treat50k
lm.i.50[["fcoli.fe.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.fcoli.i) 

## India do

df.do.i$treat <- df.do.i$treat50k
lm.i.50[["do.fe"]] <- paste0("log(do) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat50k
lm.i.50[["do.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i) 

df.do.i$treat <- df.do.i$treat50k
lm.i.50[["do.fe.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.do.i)

## India totcoli

df.totcoli.i$treat <- df.totcoli.i$treat50k
lm.i.50[["totcoli.fe"]] <- paste0("log(totcoli) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat50k
lm.i.50[["totcoli.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

df.totcoli.i$treat <- df.totcoli.i$treat50k
lm.i.50[["totcoli.fe.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.totcoli.i) 

## India nitrate

df.nitrate.i$treat <- df.nitrate.i$treat50k
lm.i.50[["nitrate.fe"]] <- paste0("log(nitrate) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat50k
lm.i.50[["nitrate.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 

df.nitrate.i$treat <- df.nitrate.i$treat50k
lm.i.50[["nitrate.fe.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.nitrate.i) 



## India tss

df.tss.i$treat <- df.tss.i$treat50k
lm.i.50[["tss.fe"]] <- paste0("log(tss) ~ treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat50k
lm.i.50[["tss.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 

df.tss.i$treat <- df.tss.i$treat50k
lm.i.50[["tss.fe.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                    "| stncode + year | 0 | stncode + year") %>% 
    as.formula() %>%
    felm(data=df.tss.i) 



s10 <- stargazer(lm.i.10[1:9],
          title="Difference-in-Difference Estimation Results, India",
          keep = "treat",
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "No", "Yes"), 3))))

s25 <- stargazer(lm.i.25[1:9],
          keep = "treat",
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "No", "Yes"), 3))))

s50 <- stargazer(lm.i.50[1:9],
          keep = "treat",
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "No", "Yes"), 3))))

star_panel(s10, s25, s50,
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 35km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>% 
star_notes_tex(note.type="caption", note="here is a note") %>%
star_sidewaystable() %>% 
star_tex_write(file="figures/did_main.tex")


