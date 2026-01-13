rm(list = ls()) # remove variables
gc(verbose = TRUE) # Garbage Collection
# load packages -----------------------------------------------------------

library(tidytable)
library(stringr)
library(lubridate)
library(sf)
library(gstat)
library(ggplot2)
library(ggspatial)

# load data ---------------------------------------------------------------

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")
nine.map <- read_sf("NTM/05-NTM-County-Year/DATA/nine.shp")
county.map <- read_sf("NTM/05-NTM-County-Year/DATA/county.shp")

# distribution  -----------------------------------------------------------
par(mfrow=c(3,5))

hist(dt$MEANTEMP, xlab = "Mean Temperature of Year", main = "MEANTEMP", col = "red")
hist(dt$MEANPRCP, xlab = "Mean Precipitation of Year", main = "MEANPRCP", col = "red")
hist(dt$MEANRH, xlab = "Mean Relative Humidity of Year", main = "MEANRH", col = "red")

hist(log(dt$Water+1), xlab = expression("Log Water Area (km"^2*")"), main = "Water", col = "blue")
hist(log(dt$Impervious+1), xlab = expression("Log Impervious Area (km"^2*")"), main = "Impervious", col = "blue")
hist(log(dt$Grassland+1), xlab = expression("Log Grassland Area (km"^2*")"), main = "Grassland", col = "blue")
hist(log(dt$Shrub+1), xlab = expression("Log Shrub Area (km"^2*")"), main = "Shrub", col = "blue")
hist(log(dt$Cropland+1), xlab = expression("Log Cropland Area (km"^2*")"), main = "Cropland", col = "blue")
hist(log(dt$Barren+1), xlab = expression("Log Barren Area (km"^2*")"), main = "Barren", col = "blue")
hist(log(dt$Wetland+1), xlab = expression("Log Wetland Area (km"^2*")"), main = "Wetland", col = "blue")
hist(log(dt$Forest+1), xlab = expression("Log Forest Area (km"^2*")"), main = "Forest", col = "blue")
hist(log(dt$Sonw_Ice+1), xlab = expression("Log Sonw_Ice Area (km"^2*")"), main = "Forest", col = "blue")

hist(dt$GDP, xlab = "Log GDP", main = "LOGGDP", col = "#FFD700")
hist(dt$POP, xlab = "Log Population Size", main = "LOGPOP", col = "#FFD700")
hist(dt$HFP, xlab = "HFP Value", main = "HFP", col = "#FFD700")

# load county map ---------------------------------------------------------
names(county.map)[1] <- c("COUNTY")
county.map <- county.map[,c("COUNTY","geometry")]


map.c.y <- data.table()
for(i in 2011:2020){
  mapi <- data.table(COUNTY = county.map$COUNTY, geometry = county.map$geometry,
                     YEAR = i)
  mapi <- left_join(mapi, dt |> mutate(R_NTM = N_NTM/N_TOT) |> select(N_NTM, R_NTM, COUNTY, YEAR),
                    by = c("COUNTY","YEAR"))
  map.c.y <- rbind(map.c.y, mapi)
  
}

max(map.c.y$R_NTM,na.rm = TRUE);min(map.c.y$R_NTM,na.rm = TRUE)

# NUM Picture -------------------------------------------------------------

p.one.num <- map.c.y |> 
  mutate(N_NTM = if_else(N_NTM == 0, NA, N_NTM),
         R_NTM = if_else(R_NTM == 0, NA, R_NTM)) |> 
  st_as_sf() |> 
  st_transform(crs = 4326) |> 
  ggplot()+
  geom_sf(mapping = aes(geometry = geometry, fill = N_NTM))+
  facet_wrap(~YEAR, nrow = 2)+
  scale_fill_viridis_c(na.value = "white", direction = -1)+
  labs(fill = "Number")+
  theme_minimal()+
  geom_sf(data = nine.map, color = "black", size = 0.5)+
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_fancy_orienteering,
    height = unit(2, "cm"),
    width  = unit(2, "cm")
  ) +
  theme(text = element_text(family = "serif"),
        axis.text = element_blank(),
        panel.grid = element_blank(),
        strip.text = element_text(size = 30),
        legend.title = element_text(size = 30, vjust = 3),
        legend.text = element_text(size = 30),
        legend.key.height = unit(50,"pt"),
        plot.background = element_rect(fill = "white", color = "white"))

ggsave(filename = "NTM/05-NTM-County-Year/NUM-County-Year-OneLegend.tiff", 
       plot = p.one.num,
       width = 25, height = 10)


# RATE Picture ------------------------------------------------------------
p.one.rate <- map.c.y |> 
  mutate(N_NTM = if_else(N_NTM == 0, NA, N_NTM),
         R_NTM = if_else(R_NTM == 0, NA, R_NTM)) |> 
  st_as_sf() |> 
  st_transform(crs = 4326) |> 
  ggplot()+
  geom_sf(mapping = aes(geometry = geometry, fill = R_NTM))+
  facet_wrap(~YEAR, nrow = 2)+
  scale_fill_viridis_c(na.value = "white", direction = -1)+
  labs(fill = "Percent")+
  theme_minimal()+
  geom_sf(data = nine.map, color = "black", size = 0.5)+
  theme(text = element_text(family = "serif"),
        axis.text = element_blank(),
        panel.grid = element_blank(),
        strip.text = element_text(size = 30),
        legend.title = element_text(size = 25, vjust = 3),
        legend.text = element_text(size = 25),
        legend.key.height = unit(50,"pt"),
        plot.background = element_rect(fill = "white", color = "white"))

ggsave(filename = "NTM/05-NTM-County-Year/Rate-County-Year-OneLegend.tiff", 
       plot = p.one.rate,
       width = 25, height = 10)






















