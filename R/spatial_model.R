library(tidyverse)
library(readstata13)
library(pbapply)
library(sf)
library(Matrix)
library(lfe)
library(stats4)

dat_dir <- "data/wb_india/WorldBank_WaterQualityData_India/"

## Pollution data
df.cpcb <- read.dta13(paste0(dat_dir, "cpcb_data_all.dta"))
df.cwc <- read.dta13(paste0(dat_dir, "cwc_data_all.dta"))

## STP data
stn_pairs <- read.csv("data/india_stn_pairs_distances.csv")
stn_stp <- read.csv("data/india_stn_stp_pairs_distances.csv")
stp <- read.csv("data/stp_clean.csv")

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

## lights data
lights <- read.csv("data/india_station_lights_1k.csv") %>%
    select(-system.index, -.geo, -lngtd_f, -lttd_fn) %>%
    gather("year", "lights", -stncode) %>%
    mutate(year = as.numeric(as.character(substr(year, 2, 5))))


years <- unique(df.fcoli$year)

closest_downstream <- function(stn, yr){
    stn_year <- unique(df.fcoli$stncode[df.fcoli$year == yr])
    stn_pairs_year  <- stn_pairs %>%
        filter(down_station %in% stn_year, up_station %in% stn_year)
    down_stn <- stn_pairs_year %>%
        filter(up_station == stn) %>%
        mutate(mindist=min(dist)) %>%
        filter(dist==mindist) 
    if (dim(down_stn)[1] == 1){
        out <- list(down_stn$down_station, down_stn$dist)
    }
    else out <- NA
    return(out)
}

down_index <- function(i){
    stn <- df.fcoli$stncode[i]
    yr <- df.fcoli$year[i]
    cd <- closest_downstream(stn, yr)
    if (!is.na(cd)){
        j <- which(df.fcoli$stncode == cd[[1]] & df.fcoli$year == yr)
        Jvec <<- c(Jvec, j)
        Ivec <<- c(Ivec, i)
        Dvec <<- c(Dvec, cd[[2]])
    }
}

Ivec <- c()
Jvec <- c()
Dvec <- c()
for (i in 1:dim(df.fcoli)[1]){
    down_index(i)
    if (i %% 1000 == 0){
        print(paste0(100*i/dim(df.fcoli)[1], "% complete"))
    }
}

save(df.fcoli, Ivec, Jvec, Dvec, file="data/fcoli_data.RData")

load("data/fcoli_data.RData")

## Create treatment distance vector
## Make list of distances to each (immediately) upstream stp open in time t
max_year <- max(df.fcoli$year)
min_year <- min(df.fcoli$year)

stp.trunc <- stp %>%
    filter(year < max_year & year > min_year)

stp.list <- lapply(stp.trunc$index, function(i){
    open_year <- stp.trunc$year[stp.trunc$index==i][1]
    data.frame(stp = i, year = seq(open_year, max_year))
})             

df.stp <- do.call(rbind, stp.list) 

year_closest_down <- function(i){
    year <- df.stp$year[i]
    stp_i <- df.stp$stp[i]
    year_stations <- unique(df.fcoli$stncode[df.fcoli$year == year])
    down_stations <- stn_stp %>%
        filter(stp == stp_i & stncode %in% year_stations)
    min_dist <- min(down_stations$dist)
    closest_ind <- which(down_stations$dist == min_dist)
    down_stn <- down_stations$stncode[closest_ind]
    if (length(down_stn) == 1){
        out <- c(down_stn, min_dist)
    } else out <- c(NA, NA)
    return(out)
}

df.stp$stncode <- pbsapply(1:length(df.stp$stp),
      function(x) { year_closest_down(x)[1] }, cl=3)

df.stp$dist <- pbsapply(1:length(df.stp$stp),
      function(x) { year_closest_down(x)[2] }, cl=3)

df.stp <- df.stp %>% filter(!is.na(dist))
    
TK_vec <- sapply(min(df.stp$year):max(df.stp$year), function(y){
    stns_y <- df.stp$stncode[df.stp$year == y]
    return(max(table(stns_y)))})


N <- length(df.coli$fcoli)
y <- df.fcoli$fcoli
x <- df.f$lights
s <- factor(df.fcoli$stncode)
t <- factor(df.fcoli$year)
fl <- list(s, t)
    
loglik <- function(lambda, sigma2){
    ld <- exp(-lambda*Dvec)
    W <- sparseMatrix(i = Ivec, j = Jvec, x = ld, dims=c(N,N))
    wy <- W%*%y
    stars <- demeanlist(list(y, wy[,1]),  fl)
    e <- stars[[1]] - stars[[2]]
    ee <- sum(e*e)
    LL <- (N/2)*log(pi*sigma2) + ee/(2*sigma2)
    return(LL)
}


mle1 <- mle(loglik, start=list(lambda=1, sigma2=5), lower=c(0.001,0.001),
            method="L-BFGS-B")    
summary(mle1)



## lights

    df.f <- df.fcoli %>%
    left_join(lights) %>%
    filter(!is.na(lights))

closest_downstream2 <- function(stn, yr){
    stn_year <- unique(df.f$stncode[df.f$year == yr])
    stn_pairs_year  <- stn_pairs %>%
        filter(down_station %in% stn_year, up_station %in% stn_year)
    down_stn <- stn_pairs_year %>%
        filter(up_station == stn) %>%
        mutate(mindist=min(dist)) %>%
        filter(dist==mindist) 
    if (dim(down_stn)[1] == 1){
        out <- list(down_stn$down_station, down_stn$dist)
    }
    else out <- NA
    return(out)
}

down_index2 <- function(i){
    stn <- df.f$stncode[i]
    yr <- df.f$year[i]
    cd <- closest_downstream2(stn, yr)
    if (!is.na(cd)){
        j <- which(df.f$stncode == cd[[1]] & df.f$year == yr)
        Jvec <<- c(Jvec, j)
        Ivec <<- c(Ivec, i)
        Dvec <<- c(Dvec, cd[[2]])
    }
}

Ivec <- c()
Jvec <- c()
Dvec <- c()
for (i in 1:dim(df.f)[1]){
    down_index2(i)
    if (i %% 1000 == 0){
        print(paste0(100*i/dim(df.f)[1], "% complete"))
    }
}

N <- dim(df.f)[1]
y <- df.f$fcoli
x <- log(df.f$lights+.01)
s <- factor(df.f$stncode)
t <- factor(df.f$year)
fl <- list(s, t)

loglik2 <- function(lambda, sigma2, beta){
    ld <- exp(-lambda*Dvec)
    W <- sparseMatrix(i = Ivec, j = Jvec, x = ld, dims=c(N,N))
    wy <- W%*%y
    stars <- demeanlist(list(y, wy[,1], x), fl)
    e <- stars[[1]] - stars[[2]] - beta*stars[[3]]
    ee <- sum(e*e)
    LL <- (N/2)*log(pi*sigma2) + ee/(2*sigma2)
    return(LL)
}

mle2 <- mle(loglik2, start=list(lambda=1, sigma2=5, beta=0),
            lower=c(0.001,0.001, -Inf),  method="L-BFGS-B")    
summary(mle2)




