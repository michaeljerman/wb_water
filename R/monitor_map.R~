library(tidyverse)
library(OpenStreetMap)
library(sf)

stp <- st_read("data/plants.shp")
stp.c <- st_read("data/china_plants.shp")

location = c(min(stp$long)-4, min(stp$lat)-3, max(stp$long)+5.5, max(stp$lat)+2)

# Fetch the map
ind = get_map(location = location, source = "osm")

p <- ggmap(ind) +
    geom_point(data=stp, aes(x=long, y=lat), color="red") +
    theme_bw() + xlab("") + ylab("")
ggsave(filename="figures/stpmap.png", plot=p, width=7, height=7)


location.c = c(min(stp.c$long)-4, min(stp.c$lat)-3, max(stp.c$long)+5.5, max(stp.c$lat)+2)

# Fetch the map
chn = get_map(location = location.c, source = "osm")

p.c <- ggmap(chn) +
    geom_point(data=stp.c, aes(x=long, y=lat), color="red") +
    theme_bw() + xlab("") + ylab("")
p.c

ggsave(filename="figures/stpmap_c.png", plot=p.c, width=7, height=7)
