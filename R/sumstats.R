library(tidyverse)
library(readstata13)
library(pbapply)
library(lfe)
library(stargazer)
library(starpolishr)

ind_dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"
c_dat_dir <- "data/wb_china/"

## df.poll.i <-read.dta13("data/wb_india/wqdata_surfacewater.dta") %>%
df.poll.i <-read.dta13("data/wb_india/wqdata_surfacewater_v2.dta") %>%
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

df.poll.c$treat25k <- pbsapply(1:dim(df.poll.c)[1], function(i){
    treat_fun_c(df.poll.c$stncode[i], df.poll.c$year[i], 25)},
    cl = 3)

df.poll.c$treat50k <- pbsapply(1:dim(df.poll.c)[1], function(i){
    treat_fun_c(df.poll.c$stncode[i], df.poll.c$year[i], 50)},
    cl = 3)

df.poll.c <- df.poll.c %>%
    group_by(stncode) %>%
    mutate(T25 = max(treat25k),
           T50 = max(treat50k))

china_reg <- function(d){
    lm.c <- list()

    ## China nh3
    df.nh3.c <- df.poll.c %>%
        filter(!is.na(nh3), nh3>0) 

    df.nh3.c$treat <- df.nh3.c[[paste0("treat", d, "k")]]
    df.nh3.c$T <- df.nh3.c[[paste0("T", d)]]
    lm.c[["nh3.fe"]] <- paste0("log(nh3) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nh3.c) 

    lm.c[["nh3.t"]] <- paste0("log(nh3) ~ treat + t + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nh3.c) 

    lm.c[["nh3.fe.t"]] <- paste0("log(nh3) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nh3.c) 

    ## China cod
    df.cod.c <- df.poll.c %>%
        filter(!is.na(cod), cod>0) 

    df.cod.c$treat <- df.cod.c[[paste0("treat", d, "k")]]
    df.cod.c$T <- df.cod.c[[paste0("T", d)]]
    lm.c[["cod.fe"]] <- paste0("log(cod) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.c) 

    lm.c[["cod.t"]] <- paste0("log(cod) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.c) 

    lm.c[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.c) 

    return(lm.c)
}

china.l <- pblapply(c("25", "50"), china_reg, cl=2)

s25.c <- stargazer(china.l[[1]],
          title="Difference-in-Difference Estimation Results, China",
          keep = c("treat", "T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

s50.c <- stargazer(china.l[[2]],
          keep = c("treat", "T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

star_panel(s25.c, s50.c,
           panel.names=c("$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Monitoring station by year standard errors in parentheses.") %>%
    star_sidewaystable() %>% 
    star_tex_write(file="figures/did_china.tex")




################################ India regs

df.poll.i$treat10k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 10)},
    cl = 3)

df.poll.i$treat25k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 25)},
    cl = 3)

df.poll.i$treat50k <- pbsapply(1:dim(df.poll.i)[1], function(i){
    treat_fun_i(df.poll.i$stncode[i], df.poll.i$year[i], 50)},
    cl = 3)

df.poll.i <- df.poll.i %>%
    group_by(stncode) %>%
    mutate(T10 = max(treat10k),
           T25 = max(treat25k),
           T50 = max(treat50k))


india_reg_main <- function(d){
    lm.i <- list()

    ## India bod
    df.bod.i <- df.poll.i %>%
        filter(!is.na(bod), bod>0) 

    df.bod.i$treat <- df.bod.i[[paste0("treat", d, "k")]]
    df.bod.i$T <- df.bod.i[[paste0("T", d)]]
    lm.i[["bod.fe"]] <- paste0("log(bod) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.bod.i) 

    lm.i[["bod.t"]] <- paste0("log(bod) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.bod.i) 

    lm.i[["bod.fe.t"]] <- paste0("log(bod) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.bod.i) 
    

    ## India cod
    df.cod.i <- df.poll.i %>%
        filter(!is.na(cod), cod>0) 

    df.cod.i$treat <- df.cod.i[[paste0("treat", d, "k")]]
    df.cod.i$T <- df.cod.i[[paste0("T", d)]]
    lm.i[["cod.fe"]] <- paste0("log(cod) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.i) 

    lm.i[["cod.t"]] <- paste0("log(cod) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.i) 

    lm.i[["cod.fe.t"]] <- paste0("log(cod) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.cod.i)

    ## India fcoli
    df.fcoli.i <- df.poll.i %>%
        filter(!is.na(fcoli), fcoli>0) 

    df.fcoli.i$treat <- df.fcoli.i[[paste0("treat", d, "k")]]
    df.fcoli.i$T <- df.fcoli.i[[paste0("T", d)]]
    lm.i[["fcoli.fe"]] <- paste0("log(fcoli) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.fcoli.i) 

    lm.i[["fcoli.t"]] <- paste0("log(fcoli) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.fcoli.i) 

    lm.i[["fcoli.fe.t"]] <- paste0("log(fcoli) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.fcoli.i) 

    return(lm.i)
}

india.m.10 <- india_reg_main("10")

s10.i <- stargazer(india.m.10,
          title="Difference-in-Difference Estimation Results, India",
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

rm(india.m.10)
gc()

india.m.25 <- india_reg_main("25")

s25.i <- stargazer(india.m.25,
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))


rm(india.m.25)
gc()

india.m.50 <- india_reg_main("50")

s50.i <- stargazer(india.m.50,
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

rm(india.m.50)
gc()

star_panel(s10.i, s25.i, s50.i,
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Monitoring station by year standard errors in parentheses.") %>%
    star_sidewaystable() %>% 
    star_tex_write(file="figures/did_india_main.tex")




india_reg_other <- function(d){
    lm.i <- list()

    ## India do
    df.do.i <- df.poll.i %>%
        filter(!is.na(do), do>0) 

    df.do.i$treat <- df.do.i[[paste0("treat", d, "k")]]
    df.do.i$T <- df.do.i[[paste0("T", d)]]
    lm.i[["do.fe"]] <- paste0("log(do) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.do.i) 

    lm.i[["do.t"]] <- paste0("log(do) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.do.i) 

    lm.i[["do.fe.t"]] <- paste0("log(do) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.do.i) 

    ## India totcoli
    df.totcoli.i <- df.poll.i %>%
        filter(!is.na(totcoli), totcoli>0) 

    df.totcoli.i$treat <- df.totcoli.i[[paste0("treat", d, "k")]]
    df.totcoli.i$T <- df.totcoli.i[[paste0("T", d)]]
    lm.i[["totcoli.fe"]] <- paste0("log(totcoli) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.totcoli.i) 

    lm.i[["totcoli.t"]] <- paste0("log(totcoli) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.totcoli.i) 

    lm.i[["totcoli.fe.t"]] <- paste0("log(totcoli) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.totcoli.i)

    ## India nitrate
    df.nitrate.i <- df.poll.i %>%
        filter(!is.na(nitrate), nitrate>0) 

    df.nitrate.i$treat <- df.nitrate.i[[paste0("treat", d, "k")]]
    df.nitrate.i$T <- df.nitrate.i[[paste0("T", d)]]
    lm.i[["nitrate.fe"]] <- paste0("log(nitrate) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nitrate.i) 

    lm.i[["nitrate.t"]] <- paste0("log(nitrate) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nitrate.i) 

    lm.i[["nitrate.fe.t"]] <- paste0("log(nitrate) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.nitrate.i) 


    ## India tss
    df.tss.i <- df.poll.i %>%
        filter(!is.na(tss), tss>0) 

    df.tss.i$treat <- df.tss.i[[paste0("treat", d, "k")]]
    df.tss.i$T <- df.tss.i[[paste0("T", d)]]
    lm.i[["tss.fe"]] <- paste0("log(tss) ~ treat",
                                  "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.tss.i) 

    lm.i[["tss.t"]] <- paste0("log(tss) ~ treat + t:T + t:treat",
                                 "| stncode + year | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.tss.i) 

    lm.i[["tss.fe.t"]] <- paste0("log(tss) ~ treat + factor(stncode):t + t:treat",
                                    "| stncode | 0 | stncode + year") %>% 
        as.formula() %>%
        felm(data=df.tss.i) 
    

    return(lm.i)
}



india.o.10 <- india_reg_other("10")

s10.i <- stargazer(india.o.10[1:6],
          title="Difference-in-Difference Estimation Results, India",
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

s10.i.b <- stargazer(india.o.10[7:12],
          title="Difference-in-Difference Estimation Results, India",
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))


rm(india.o.10)
gc()

india.o.25 <- india_reg_other("25")

s25.i <- stargazer(india.o.25[1:6],
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

s25.i.b <- stargazer(india.o.25[7:12],
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

rm(india.o.25)
gc()

india.o.50 <- india_reg_other("50")

s50.i <- stargazer(india.o.50[1:6],
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

s50.i.b <- stargazer(india.o.50[7:12],
          keep = c("treat", "t:T"),
          no.space=T,
          covariate.labels=c("$T_{ist}$", "$D_{is}\\cdot t$", "$T_{ist}\\cdot t$"),
          keep.stat=c("rsq", "n"),
          add.lines=list(c("Year Fixed Effects", rep(c("Yes", "Yes", "No"), 3)),
                         c("Station Specific Trends", rep(c("No", "No", "Yes"), 3))))

rm(india.0.50)
gc()


star_panel(s10.i, s25.i, s50.i,
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Monitoring station by year standard errors in parentheses.") %>%
    star_tex_write(file="figures/did_india_other.tex")







star_panel(s10.i.b, s25.i.b, s50.i.b,
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Monitoring station by year standard errors in parentheses.") %>%
    star_tex_write(file="figures/did_india_other_b.tex")
