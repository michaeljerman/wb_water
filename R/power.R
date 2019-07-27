library(tidyverse)

df1 <- data.frame(beta = -seq(0, 1, .01)) %>%
    mutate(se = 0.067,
           x = seq(0,1,.01),
           crit = qnorm(0.025, 0, se),
           power = 1-pnorm(-crit, x, se))
df2 <- data.frame(beta = -seq(0, 1, .01)) %>%
    mutate(se = 0.251,
           x = seq(0,1,.01),
           crit = qnorm(0.025, 0, se),
           power = 1-pnorm(-crit, x, se))

                     


p <- ggplot(rbind(df1, df2)) +
    geom_line(aes(x=beta, y=power, color=factor(se)), lwd=1.5) +
    scale_x_continuous(limits=c(-1,0), expand=c(0,0)) +
    scale_y_continuous(limits=c(0,1), expand=c(0,.01)) +
    xlab("True Treatment Effect") +
    ylab("Probability of Detecting Pollution Reduction (5% Level)") +
    labs(color="Standard Error") +
    theme(legend.position = "top") + 
    theme_bw() 

ggsave(p, file="figures/power.png", width=7, height=5.3)
