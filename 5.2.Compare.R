rm(list = ls()) # remove variables
gc()

# load packages -----------------------------------------------------------

# packages for data cleaning
library(tidytable)
library(data.table)
library(lubridate)
library(stringr)
library(sf)

# package for draw plot
library(ggplot2)
library(ggstatsplot)
library(ggspatial)
library(GGally)
library(cowplot)
library(patchwork)


# load data and nine map --------------------------------------------------
pred_map <- readr::read_rds("NTM/05-NTM-County-Year/RESULT/Prediction_Result.rds")

pred_map <- pred_map %>% select(-IDR)

nine.map <- read_sf("NTM/05-NTM-County-Year/DATA/nine.shp")

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv") %>% select(COUNTY, YEAR, IDR)

dtbind <- left_join(pred_map, dt, by = c("COUNTY", "YEAR"))%>% 
  mutate(TARGET = (IF_NTM==1&!is.na(IF_NTM)&(IDR<0.25|is.na(IDR)))) %>% 
  mutate(RES = ifelse(TARGET, "Neglected high-risk county",NA))


# count NHRC --------------------------------------------------------------

dtbind %>% 
  dplyr::group_by(YEAR) %>% 
  dplyr::summarise(n = sum(as.numeric(RES)))

table(dtbind$YEAR, dtbind$RES, useNA = "always")

# map ---------------------------------------------------------------------


map_highrisk <- dtbind %>% 
  st_as_sf() %>% 
  st_transform(crs = 4326) %>% 
  ggplot()+
  geom_sf(mapping = aes(geometry = geometry, fill = RES))+
  facet_wrap(~YEAR, nrow = 2)+
  scale_fill_manual(values = c("#FFA500"), breaks = c("Neglected high-risk county"))+
  labs(fill = "")+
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
        legend.position = "bottom",
        legend.title = element_text(size = 30),
        legend.text = element_text(size = 30),
        legend.key.height = unit(1.5, "cm"),
        legend.key.width = unit(1.5, "cm"),
        plot.background = element_rect(fill = "white", color = "white"))


gc()

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Neglected.Map.tiff", plot = map_highrisk,
       width = 25, height = 10)


lineplot <- dtbind %>% group_by(YEAR) %>% summarise(n = sum(TARGET)) %>% 
  ggplot(mapping = aes(x = YEAR, y = n))+
  geom_point(color = "red", size = 3)+
  geom_line(color = "red", linewidth = 1.5)+
  scale_x_continuous(breaks = seq(2010,2020,2))+
  ylab("Number of neglected high-risk county")+
  xlab("Year")+
  theme(text = element_text(family = "serif"),
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 16))

lineplot
ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Neglected.Map.Line.tiff", 
       plot = lineplot ,
       width = 10, height = 6)



