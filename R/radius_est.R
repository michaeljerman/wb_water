library(tidyverse)
library(lfe)
library(stargazer)
library(starpolishr)

ind.10k <- read.csv("data/india_radius_10k")
ind.25k <- read.csv("data/india_radius_25k")
ind.50k <- read.csv("data/india_radius_50k")

chn.25k <- read.csv("data/china_radius_25k")
chn.50k <- read.csv("data/china_radius_50k")

## DID (w/ trends, with stp:year fe)
did.i.10 <- function(pol){
    pol.l <- list()
    pol.l[[1]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.10k[!is.na(ind.10k[[pol]]) & ind.10k[[pol]] > 0,])

    pol.l[[2]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " tau + downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.10k[!is.na(ind.10k[[pol]]) & ind.10k[[pol]] > 0,])

    pol.l[[3]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp) + ",
                         "   factor(tau):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.10k[!is.na(ind.10k[[pol]]) & ind.10k[[pol]] > 0,])


    return(pol.l)
}

did.i.25 <- function(pol){
    pol.l <- list()
    pol.l[[1]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.25k[!is.na(ind.25k[[pol]]) & ind.25k[[pol]] > 0,])

    pol.l[[2]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " tau + downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.25k[!is.na(ind.25k[[pol]]) & ind.25k[[pol]] > 0,])

    pol.l[[3]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp) + ",
                         "   factor(tau):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.25k[!is.na(ind.25k[[pol]]) & ind.25k[[pol]] > 0,])


    return(pol.l)
}

did.i.50 <- function(pol){
    pol.l <- list()
    pol.l[[1]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.50k[!is.na(ind.50k[[pol]]) & ind.50k[[pol]] > 0,])

    pol.l[[2]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " tau + downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.50k[!is.na(ind.50k[[pol]]) & ind.50k[[pol]] > 0,])

    pol.l[[3]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp) + ",
                         "   factor(tau):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.50k[!is.na(ind.50k[[pol]]) & ind.50k[[pol]] > 0,])


    return(pol.l)
}

main.i.10 <- lapply(c("bod", "cod", "fcoli"), did.i.10)
main.i.25 <- lapply(c("bod", "cod", "fcoli"), did.i.25)
main.i.50 <- lapply(c("bod", "cod", "fcoli"), did.i.50)

s10.i <- stargazer(main.i.10,
                   label="tab:event_india_main",
                   title="Event Study Estimation Results, India",
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s25.i <- stargazer(main.i.25,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s50.i <- stargazer(main.i.50,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))


star_panel(s10.i, s25.i, s50.i,
           ## panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Standard errors clusted at the STP level.") %>%
    star_sidewaystable() %>% 
    star_tex_write(file="figures/event_india_main.tex")



other.i.10 <- lapply(c("do", "totcoli"), did.i.10)
other.i.25 <- lapply(c("do", "totcoli"), did.i.25)
other.i.50 <- lapply(c("do", "totcoli"), did.i.50)

s10.i.o <- stargazer(other.i.10,
                   label="tab:event_india_other",
                   title="Event Study Estimation Results, India",
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s25.i.o <- stargazer(other.i.25,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s50.i.o <- stargazer(other.i.50,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))


star_panel(s10.i.o, s25.i.o, s50.i.o,
           ## panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Standard errors clusted at the STP level.") %>%
    star_tex_write(file="figures/event_india_other.tex")


other2.i.10 <- lapply(c("nitrate", "tss"), did.i.10)
other2.i.25 <- lapply(c("nitrate", "tss"), did.i.25)
other2.i.50 <- lapply(c("nitrate", "tss"), did.i.50)

s10.i.o2 <- stargazer(other2.i.10,
                   label="tab:event_india_other2",
                   title="Event Study Estimation Results, India",
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s25.i.o2 <- stargazer(other2.i.25,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))

s50.i.o2 <- stargazer(other2.i.50,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))


star_panel(s10.i.o2, s25.i.o2, s50.i.o2,
           panel.names=c("$d(i,s) < 10km$", "$d(i,s) < 25km$", "$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Standard errors clusted at the STP level.") %>%    
    star_tex_write(file="figures/event_india_other2.tex")


###### China did

did.c.25 <- function(pol){
    pol.l <- list()
    pol.l[[1]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.25k[!is.na(chn.25k[[pol]]) & chn.25k[[pol]] > 0,])

    pol.l[[2]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " tau + downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.25k[!is.na(chn.25k[[pol]]) & chn.25k[[pol]] > 0,])

    pol.l[[3]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp) + ",
                         "   factor(tau):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.25k[!is.na(chn.25k[[pol]]) & chn.25k[[pol]] > 0,])


    return(pol.l)
}

did.c.50 <- function(pol){
    pol.l <- list()
    pol.l[[1]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.50k[!is.na(chn.50k[[pol]]) & chn.50k[[pol]] > 0,])

    pol.l[[2]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " tau + downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.50k[!is.na(chn.50k[[pol]]) & chn.50k[[pol]] > 0,])

    pol.l[[3]] <- paste0("log(", pol, ") ~ ",
                         " downstream:I(as.numeric(tau >= 0)) + ",
                         " downstream:tau + ",
                         " downstream:tau:I(as.numeric(tau >= 0)) ",
                         " | factor(stncode):factor(stp) + ",
                         "   factor(tau):factor(stp)",
                         " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=chn.50k[!is.na(chn.50k[[pol]]) & chn.50k[[pol]] > 0,])


    return(pol.l)
}

main.c.50 <- lapply(c("cod", "nh3"), did.c.50)

s50.c <- stargazer(main.c.50,
                   order=c(2,1,3,4),
                   no.space=T,
                   covariate.labels=c("$T_{is\\tau}$", "$\\tau$",
                                      "$D_{is}\\cdot\\tau$",
                                      "$T_{is\\tau}\\cdot\\tau$"),
                   keep.stat=c("rsq", "n"),
                   add.lines=list(c("$\\tau\\times$STP Fixed Effects",
                                    rep(c("No", "No", "Yes"), 3))))


star_panel(s50.c,
           panel.names=c("$d(i,s) < 50km$"),
           panel.label.fontface = "bold") %>%
    star_notes_tex(note.type="caption", note="All regressions include monitoring station fixed effects. Standard errors clusted at the STP level.") %>%
    star_tex_write(file="figures/event_china.tex")


## Event study (stncode:stp fe)
e10 <- function(pol){
    i.lm <- paste0("log(", pol, ") ~ ",
           "I(as.numeric(tau==-5)):downstream + ",
           "I(as.numeric(tau==-4)):downstream + ",
           "I(as.numeric(tau==-3)):downstream + ",
           "I(as.numeric(tau==-2)):downstream + ",
           "I(as.numeric(tau==-1)):downstream + ",
           "I(as.numeric(tau==1)):downstream + ",
           "I(as.numeric(tau==2)):downstream + ",
           "I(as.numeric(tau==3)):downstream + ",
           "I(as.numeric(tau==4)):downstream + ",
           "I(as.numeric(tau==5)):downstream ",
           " | factor(stncode):factor(stp) + factor(tau):factor(stp)",
           " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.10k[!is.na(ind.10k[[pol]]) & ind.10k[[pol]] > 0,])

    coef <- i.lm$coefficients
    upper <- coef + 1.96*i.lm$cse
    lower <- coef - 1.96*i.lm$cse
    out <- data.frame(tau = seq(-5, 5)) %>%
        mutate(coef = c(coef[1:5], 0, coef[6:10]),
               upper = c(upper[1:5], 0, upper[6:10]),
               lower = c(lower[1:5], 0, lower[6:10]))

    return(out)    
}

e25 <- function(pol){
    i.lm <- paste0("log(", pol, ") ~ ",
           "I(as.numeric(tau==-5)):downstream + ",
           "I(as.numeric(tau==-4)):downstream + ",
           "I(as.numeric(tau==-3)):downstream + ",
           "I(as.numeric(tau==-2)):downstream + ",
           "I(as.numeric(tau==-1)):downstream + ",
           "I(as.numeric(tau==1)):downstream + ",
           "I(as.numeric(tau==2)):downstream + ",
           "I(as.numeric(tau==3)):downstream + ",
           "I(as.numeric(tau==4)):downstream + ",
           "I(as.numeric(tau==5)):downstream ",
           " | factor(stncode):factor(stp) + factor(tau):factor(stp)",
           " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.25k[!is.na(ind.25k[[pol]]) & ind.25k[[pol]] > 0,])

    coef <- i.lm$coefficients
    upper <- coef + 1.96*i.lm$cse
    lower <- coef - 1.96*i.lm$cse
    out <- data.frame(tau = seq(-5, 5)) %>%
        mutate(coef = c(coef[1:5], 0, coef[6:10]),
               upper = c(upper[1:5], 0, upper[6:10]),
               lower = c(lower[1:5], 0, lower[6:10]))

    return(out)    
}

e50 <- function(pol){
    i.lm <- paste0("log(", pol, ") ~ ",
           "I(as.numeric(tau==-5)):downstream + ",
           "I(as.numeric(tau==-4)):downstream + ",
           "I(as.numeric(tau==-3)):downstream + ",
           "I(as.numeric(tau==-2)):downstream + ",
           "I(as.numeric(tau==-1)):downstream + ",
           "I(as.numeric(tau==1)):downstream + ",
           "I(as.numeric(tau==2)):downstream + ",
           "I(as.numeric(tau==3)):downstream + ",
           "I(as.numeric(tau==4)):downstream + ",
           "I(as.numeric(tau==5)):downstream ",
           " | factor(stncode):factor(stp) + factor(tau):factor(stp)",
           " | 0 | stp ") %>%
        as.formula() %>%
        felm(data=ind.50k[!is.na(ind.50k[[pol]]) & ind.50k[[pol]] > 0,])

    coef <- i.lm$coefficients
    upper <- coef + 1.96*i.lm$cse
    lower <- coef - 1.96*i.lm$cse
    out <- data.frame(tau = seq(-5, 5)) %>%
        mutate(coef = c(coef[1:5], 0, coef[6:10]),
               upper = c(upper[1:5], 0, upper[6:10]),
               lower = c(lower[1:5], 0, lower[6:10]))

    return(out)    
}


polplot10 <- function(pol){
    df <- e10(pol)
    p <- ggplot(df, aes(x = tau)) +
        geom_point(aes(y = coef)) +
        geom_errorbar(aes(ymin=upper, ymax=lower)) +
        ylab(expression(T[tau])) +
        xlab(expression(tau)) + 
        geom_hline(yintercept=0) +
        geom_vline(xintercept=0, lty="dashed", alpha=.5) +
        scale_x_continuous(breaks=seq(-5, 5)) +
        geom_smooth(data=df[df$tau <= 0,], method="lm", aes(x=tau, y=coef)) +
        geom_smooth(data=df[df$tau >= 0,], method="lm", aes(x=tau, y=coef)) +    
        theme_bw()
    ggsave(p, file=paste0("figures/", pol, "_10.png"), height = 3, width=5)
}

polplot25 <- function(pol){
    df <- e25(pol)
    p <- ggplot(df, aes(x = tau)) +
        geom_point(aes(y = coef)) +
        geom_errorbar(aes(ymin=upper, ymax=lower)) +
        ylab(expression(T[tau])) +
        xlab(expression(tau)) + 
        geom_hline(yintercept=0) +
        geom_vline(xintercept=0, lty="dashed", alpha=.5) +
        scale_x_continuous(breaks=seq(-5, 5)) +
        geom_smooth(data=df[df$tau <= 0,], method="lm", aes(x=tau, y=coef)) +
        geom_smooth(data=df[df$tau >= 0,], method="lm", aes(x=tau, y=coef)) +    
        theme_bw()
    ggsave(p, file=paste0("figures/", pol, "_25.png"), height = 3, width=5)
}

polplot50 <- function(pol){
    df <- e50(pol)
    p <- ggplot(df, aes(x = tau)) +
        geom_point(aes(y = coef)) +
        geom_errorbar(aes(ymin=upper, ymax=lower)) +
        ylab(expression(T[tau])) +
        xlab(expression(tau)) + 
        geom_hline(yintercept=0) +
        geom_vline(xintercept=0, lty="dashed", alpha=.5) +
        scale_x_continuous(breaks=seq(-5, 5)) +
        geom_smooth(data=df[df$tau <= 0,], method="lm", aes(x=tau, y=coef)) +
        geom_smooth(data=df[df$tau >= 0,], method="lm", aes(x=tau, y=coef)) +    
        theme_bw()
    ggsave(p, file=paste0("figures/", pol, "_50.png"), height = 3, width=5)
}

pols <- c("bod", "cod", "fcoli", "do", "totcoli", "nitrate", "tss")
for (pol in pols){
    polplot10(pol)
    polplot25(pol)
    polplot50(pol)
}


