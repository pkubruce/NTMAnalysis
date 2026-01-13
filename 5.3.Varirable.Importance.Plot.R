rm(list = ls())
# load packages -----------------------------------------------------------
library(data.table)
library(tidyverse)
library(openxlsx)


# load reference ----------------------------------------------------------
vimp <- read.xlsx("NTM/05-NTM-County-Year/RESULT/vimp.xlsx", sheet = 3)

# full model --------------------------------------------------------------
model1 <- read.csv("NTM/05-NTM-County-Year/RESULT/2-1.Total.Model.Variable.Importance.csv")

model1 <- left_join(model1, vimp, by = "feature")

vimp1 <- model1 %>% ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=type)) +
  geom_point(size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  theme_bw(base_size = 12) +
  scale_color_manual(values = c("red", "blue", "#FFD700"), 
                     breaks = c("Climatic", "Ecological", "Socioeconomical"))+
  theme(legend.position = "none",
        text = element_text(family = "serif"),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Model1.tiff",
       plot = vimp1, width = 8, height = 5)
# model 2 -----------------------------------------------------------------
model2 <- read.csv("NTM/05-NTM-County-Year/RESULT/2-2.Filter.Model.Variable.Importance.csv")

model2 <- left_join(model2, vimp, by = "feature")

vimp2 <- model2 %>% ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=type)) +
  geom_point(size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  theme_bw(base_size = 12) +
  scale_color_manual(values = c("red", "blue", "#FFD700"), 
                     breaks = c("Climatic", "Ecological", "Socioeconomical"))+
  theme(legend.position = "none",
        text = element_text(family = "serif"),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Model2.tiff",
       plot = vimp2, width = 8, height = 5)
# final model -------------------------------------------------------------
model3 <- read.csv("NTM/05-NTM-County-Year/RESULT/2-3.Select.Model.Variable.Importance.csv")

model3 <- left_join(model3, vimp, by = "feature")

vimp3 <- model3 %>% ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=type)) +
  geom_point(size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  theme_bw(base_size = 12) +
  scale_color_manual(values = c("red", "blue", "#FFD700"), 
                     breaks = c("Climatic", "Ecological", "Socioeconomical"))+
  theme(legend.position = "none",
        text = element_text(family = "serif"),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Model3.tiff",
       plot = vimp3, width = 8, height = 5)



