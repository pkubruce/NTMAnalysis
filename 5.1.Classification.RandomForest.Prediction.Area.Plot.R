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
library(GGally)
library(cowplot)
library(patchwork)


# load data and nine map --------------------------------------------------
pred_map <- readr::read_rds("NTM/05-NTM-County-Year/RESULT/Prediction_Result.rds")

test <- pred_map %>% filter(is.na(TB_RATE))

nine.map <- read_sf("NTM/05-NTM-County-Year/DATA/nine.shp")

# plot if -----------------------------------------------------------------

map_prediction <- pred_map %>% 
  filter(!is.na(YEAR)) %>% 
  mutate(IF_NTM = replace_na(IF_NTM, 99)) %>% 
  mutate(IF_NTM = factor(IF_NTM, c(0,1,99), c("Low-risk", "High-risk", "Insufficient Data"))) %>% 
  st_as_sf() %>% 
  st_transform(crs = 4326) %>% 
  ggplot()+
  geom_sf(mapping = aes(geometry = geometry, fill = IF_NTM))+
  facet_wrap(~YEAR, nrow = 2)+
  scale_fill_manual(values = c("grey","#287b8b","white"))+
  labs(fill = "")+
  theme_minimal()+
  geom_sf(data = nine.map, color = "black", size = 0.5)+
  theme(text = element_text(family = "serif"),
        axis.text = element_blank(),
        panel.grid = element_blank(),
        strip.text = element_text(size = 30),
        legend.position = "bottom",
        legend.title = element_text(size = 25),
        legend.text = element_text(size = 25),
        plot.background = element_rect(fill = "white", color = "white"))


gc()

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Prediction.Map.tiff", plot = map_prediction,
       width = 25, height = 10)

gc()

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Prediction.Map.pdf", plot = map_prediction,
       width = 25, height = 10)

gc()


# plot probability --------------------------------------------------------

min(pred_map$ntm.prob, na.rm = TRUE)

max(pred_map$ntm.prob, na.rm = TRUE)

map_probability <- pred_map %>% 
  filter(!is.na(YEAR)) %>% 
  st_as_sf() %>% 
  st_transform(crs = 4326) %>% 
  ggplot()+
  geom_sf(mapping = aes(geometry = geometry, fill = ntm.prob))+
  facet_wrap(~YEAR, nrow = 2)+
  scale_fill_viridis_c(option = "D", direction = -1, 
                       breaks = seq(0,0.9,0.1), na.value = "white") + 
  labs(fill = "Probability")+
  theme_minimal()+
  geom_sf(data = nine.map, color = "black", size = 0.5)+
  guides(fill = guide_colorbar(barheight = unit(15,"cm"), label.position = "left"))+
  theme(text = element_text(family = "serif"),
        axis.text = element_blank(),
        panel.grid = element_blank(),
        strip.text = element_text(size = 30),
        legend.title = element_text(size = 20),
        legend.text = element_text(size = 20),
        plot.background = element_rect(fill = "white", color = "white"))

gc()

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Probability.Map.tiff", plot = map_probability,
       width = 25, height = 10)

gc()

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/Probability.Map.pdf", plot = map_probability,
       width = 25, height = 10)

gc()








