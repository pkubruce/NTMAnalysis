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

get.partial.value <- function(i){
  l <- pdp$pData[[i]]
  
  data.frame(xvar.name = l$xvar.name,
             x = l$x.uniq,
             y = l$yhat)
}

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


# filter the data ---------------------------------------------------------

dt.rf <- filter(dt, IDR>=0.25, N_TOT>=20) |> 
  select(-YEAR, -COUNTY, -R_NTM, -N_TOT, -N_NTM, -TOT, -MAXTEMP, 
         -MINTEMP, -MAXRH, -MINRH, -TEMPRANGE, -RHRANGE, -EXTTEMP_10, -EXTTEMP_90) |> 
  na.omit()


# select the suitable the formula -----------------------------------------

o.filter <- randomForestSRC::tune(formula = IF_NTM ~ .,
                                  data = dt.rf, 
                                  rfq = TRUE, ntreeTry = 500)

model.filter <- rfsrc(formula = IF_NTM ~ .,
                      data = dt.rf,
                      ntree = 500,
                      mtry = as.numeric(o.filter$optimal[2]),
                      nodesize = as.numeric(o.filter$optimal[1]),
                      do.trace = FALSE,
                      importance = "permute",
                      statistics = T)

oo.filter <- subsample(model.filter, verbose = TRUE, B = 100, importance = "permute")

vimpCI.filter <- extract.subsample(oo.filter)$var.jk.sel.Z

var_name <- rownames(vimpCI.filter)[vimpCI.filter[,"signif"]]
var_name <- var_name[var_name!="IDR"]

select.formula <- paste0("IF_NTM ~ ", paste0(var_name, collapse = " + "))

partial_pdp <- data.frame()

for(i in 1:50){
  
  set.seed(i*99)
  
  sample <- sample.split(dt.rf$IF_NTM, SplitRatio = .8)  # make sample  # 2:8
  
  dt.train.rf <- subset(dt.rf, sample == TRUE)
  
  dt.test.rf <- subset(dt.rf, sample == FALSE)
  
  # tune the model of train dataset
  o.select <- randomForestSRC::tune(formula = as.formula(select.formula),
                                    data = dt.train.rf, 
                                    rfq = TRUE, ntreeTry = 500)
  # out-of-sample test
  model.select <- rfsrc(formula = as.formula(select.formula),
                        data = dt.train.rf,
                        ntree = 500,
                        mtry = as.numeric(o.select$optimal[2]),     
                        nodesize = as.numeric(o.select$optimal[1]),
                        do.trace = FALSE,
                        importance = "permute",
                        statistics = T)
  
  pdp <- plot.variable(model.select, xvar.names = var_name, partial = TRUE, show.plot = FALSE)
  
  dout <- map_dfr(1:length(var_name), get.partial.value) %>% mutate(iter = i) %>% as.data.frame()
  
  partial_pdp <- rbind(partial_pdp, dout)
}

rm(dout, i)

fwrite(row.names = FALSE, x = partial_pdp, file = "NTM/05-NTM-County-Year/RESULT/Select.Model.Partial.Dependence.Plot.csv")



