library(tidyverse)
library(lfe)
library(stargazer)
library(starpolishr)

ind.10k <- read.csv("data/india_radius_10k")
ind.25k <- read.csv("data/india_radius_25k")
ind.50k <- read.csv("data/india_radius_50k")

chn.25k <- read.csv("data/china_radius_25k")
chn.50k <- read.csv("data/india_radius_50k")

ind_est10 <- function(pol){
    i.lm <- paste0("log(", pol, ") ~ ",
           "I(as.numeric(tau==-5)):downstream + ",
           "I(as.numeric(tau==-4)):downstream + ",
           "I(as.numeric(tau==-3)):downstream + ",
           "I(as.numeric(tau==-2)):downstream + ",
           "I(as.numeric(tau==0)):downstream + ",
           "I(as.numeric(tau==1)):downstream + ",
           "I(as.numeric(tau==2)):downstream + ",
           "I(as.numeric(tau==3)):downstream + ",
           "I(as.numeric(tau==4)):downstream + ",
           "I(as.numeric(tau==5)):downstream + ",
           "downstream",
           " | stncode + factor(tau):factor(stp)",
           " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.10k[!is.na(ind.10k[[pol]]) & ind.10k[[pol]] > 0,])
    return(i.lm)
}

stargazer(ind_est10("nitrate"), type="text")
