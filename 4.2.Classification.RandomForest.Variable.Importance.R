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

# pacakge for output
library(gtsummary)
library(flextable)
library(officer)

# package for analysis
library(randomForestSRC)
library(caTools)
library(tidyr)

library(foreach)
library(doParallel)

# load data ---------------------------------------------------------------

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")
dt$R_NTM <- dt$N_NTM/dt$N_TOT
dt <- rename(dt, LOGGDP = GDP, LOGPOP = POP, 
             WATER = Water, IMPERVIOUS = Impervious, BARREN = Barren, SNOW_ICE = Sonw_Ice, SHRUB = Shrub,
             CROPLAND = Cropland, FOREST = Forest, WATERLAND = Wetland, GRASSLAND = Grassland)
dt <- mutate(dt, IF_NTM = ifelse(N_NTM>0,1,0))
dt$IF_NTM <- factor(dt$IF_NTM,c(1,0))
dt <- filter(dt, LOGPOP>=log(9000,base = 10^4))
dt <- as.data.frame(dt)
names(dt)
par(mfrow = c(3,3))
for(i in 20:28){dt[,i] <- log(dt[,i]+1); hist(dt[,i], main = names(dt)[i], xlab = "")}
par(mfrow = c(1,1))


# IDR select --------------------------------------------------------------

dt.full <- dt |> 
  select(-YEAR, -COUNTY, -R_NTM, -N_TOT, -N_NTM, -TOT, -SNOW_ICE,
         -MAXTEMP, -MINTEMP, -MAXRH, -MINRH, -TEMPRANGE, -RHRANGE,
         -EXTTEMP_10, -EXTTEMP_90) |> 
  na.omit()

o.total <- randomForestSRC::tune(IF_NTM ~ ., 
                                 data = dt.full, 
                                 rfq = TRUE, ntreeTry = 500)

# out-of-sample test
model.total <- rfsrc(formula = IF_NTM ~ .,
                     data = dt.full,
                     ntree = 500,
                     mtry = as.numeric(o.total$optimal[2]),
                     nodesize = as.numeric(o.total$optimal[1]),
                     do.trace = FALSE,
                     importance = "permute",
                     statistics = T)

model.total

oo.total <- subsample(model.total, verbose = TRUE, B = 100)

total.vimpCI <- extract.subsample(oo.total)$var.jk.sel.Z
total.vimpCI$feature <- rownames(total.vimpCI)

idr.effect <- plot.variable(model.total, xvar.names = "IDR", 
                            smooth.lines = TRUE, partial = TRUE)


# @ plot vimpCI of total model --------------------------------------------

p.total.vimpCI <- total.vimpCI %>% 
  as.data.table() %>% 
  ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=feature)) +
  geom_point(size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  theme_bw(base_size = 12) +
  theme(legend.position = "none",
        text = element_text(family = "serif"),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 
 
ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Total Model.pdf",
       plot = p.total.vimpCI, width = 8, height = 5)

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Total Model.png",
       plot = p.total.vimpCI, width = 8, height = 5)

# @ plot idr pdp ----------------------------------------------------------

idr.plot <- function(){
  x <- idr.effect$pData[[c(1, 5)]]
  y <- idr.effect$pData[[c(1, 2)]]
  curve_values <- loess(y~x)
  plot(x, y, main = "Partial Dependence Plot for Identification Rate", xlab = "IDR",
       ylab = "Probability of NTM", family = "serif")
  lines(x = x , y = predict(curve_values), col = "red")
  abline(v = 0.15, col = "orange")
  abline(v = 0.20, col = "green")
  abline(v = 0.25, col = "blue")
  abline(v = 0.30, col = "black")
  legend("bottomright",
         legend = c("0.15","0.20","0.25","0.30"),
         col = c("orange","green", "blue", "black"),
         lty = rep(1, 4))
  rm(x, y, curve_values)
}

pdf(file = "NTM/05-NTM-County-Year/PDP of IDR in Total Model.pdf", 
    width = 7, height = 5,
    family = "serif")
idr.plot()
dev.off()

png(file = "NTM/05-NTM-County-Year/PDP of IDR in Total Model.png", 
    width = 700, height = 500,
    family = "serif")
idr.plot()
dev.off()


# filter data -------------------------------------------------------------
dt.rf <- filter(dt, IDR>=0.25, N_TOT>=20) |> 
  select(-YEAR, -COUNTY, -R_NTM, -N_TOT, -N_NTM, -TOT, -MAXTEMP, 
         -MINTEMP, -MAXRH, -MINRH, -TEMPRANGE, -RHRANGE, -EXTTEMP_10, -EXTTEMP_90) |> 
  na.omit()

nrow(dt.rf)/nrow(dt.full)

nrow(dt.rf)

o.filter <- randomForestSRC::tune(formula = IF_NTM ~ .,
                                  data = dt.rf, 
                                  rfq = TRUE, ntreeTry = 500)
#out-of-sample test
model.filter <- rfsrc(formula = IF_NTM ~ .,
                      data = dt.rf,
                      ntree = 500,
                      mtry = as.numeric(o.filter$optimal[2]),
                      nodesize = as.numeric(o.filter$optimal[1]),
                      do.trace = FALSE,
                      importance = "permute",
                      statistics = T)

model.filter

oo.filter <- subsample(model.filter, verbose = TRUE, B = 100, importance = "permute")

filter.vimpCI <- extract.subsample(oo.filter)$var.jk.sel.Z
filter.vimpCI$feature <- rownames(filter.vimpCI)

# @ plot vimpCI of filter model -------------------------------------------

p.filter.vimpCI <- filter.vimpCI %>% 
  mutate(signif.f = ifelse(signif,"Statistically Significant", "Not Statistically Significant")) %>% 
  as.data.table() %>% 
  ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=feature)) +
  geom_point(aes(shape = signif.f), size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  guides(color = "none")+
  theme_bw(base_size = 12) +
  theme(text = element_text(family = "serif"),
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Filter Model.pdf",
       plot = p.filter.vimpCI, width = 8, height = 5)

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of Filter Model.png",
       plot = p.filter.vimpCI, width = 8, height = 5)

# move forward ------------------------------------------------------------
vimpCI.filter <- extract.subsample(oo.filter)$var.jk.sel.Z

var_name <- rownames(vimpCI.filter)[vimpCI.filter[,"signif"]]
var_name <- var_name[var_name!="IDR"]

select.formula <- paste0("IF_NTM ~ ", paste0(var_name, collapse = " + "))

o.select <- randomForestSRC::tune(formula = as.formula(select.formula),
                                  data = dt.rf, 
                                  rfq = TRUE, ntreeTry = 500)

model.select <- rfsrc(formula = as.formula(select.formula),
                      data = dt.rf,
                      ntree = 500,
                      mtry = as.numeric(o.select$optimal[2]),
                      nodesize = as.numeric(o.select$optimal[1]),
                      do.trace = FALSE,
                      importance = "permute",
                      statistics = T)

model.select

oo.select <- subsample(model.select, verbose = TRUE, B = 100, importance = "permute")

vimpCI <- extract.subsample(oo.select)$var.jk.sel.Z
vimpCI$feature <- rownames(vimpCI)

# @ plot vimpCI of select model -------------------------------------------

p.vimpCI <- vimpCI %>% 
  as.data.table() %>% 
  ggplot(mapping = aes(x = reorder(feature, -mean), y = mean, color=feature)) +
  geom_point(size = 3) + xlab('Feature') + ylab('Importance') + 
  ggtitle('Classification of NTM') + 
  geom_errorbar(aes(ymin = lower, ymax = upper), 
                position = "dodge", width = 0.4, size = 1) +
  geom_hline(yintercept = 0, color = "black", linetype = "dashed")+
  coord_flip() +
  theme_bw(base_size = 12) +
  theme(legend.position = "none",
        text = element_text(family = "serif"),
        plot.title = element_text(hjust = 0.5, size = 20),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 15),
        plot.margin = margin(t = 30, b = 30, r = 30, l = 30)) 

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of End Model.pdf",
       plot = p.vimpCI, width = 8, height = 5)

ggsave(filename = "NTM/05-NTM-County-Year/Variable Importance of End Model.png",
       plot = p.vimpCI, width = 8, height = 5)

# save the table file -----------------------------------------------------


fwrite(row.names = FALSE, x = total.vimpCI %>% as.data.table(), 
       file = "NTM/05-NTM-County-Year/RESULT/2-1.Total.Model.Variable.Importance.csv")


fwrite(row.names = FALSE, x = filter.vimpCI %>% as.data.table(), 
       file = "NTM/05-NTM-County-Year/RESULT/2-2.Filter.Model.Variable.Importance.csv")

fwrite(row.names = FALSE, x = vimpCI %>% as.data.table(), 
       file = "NTM/05-NTM-County-Year/RESULT/2-3.Select.Model.Variable.Importance.csv")





















